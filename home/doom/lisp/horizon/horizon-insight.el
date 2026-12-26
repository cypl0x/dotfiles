;;; horizon-insight.el --- One number worth knowing, beside the level  -*- lexical-binding: t; -*-

;;; Commentary:

;; On the home view, right of the level, stands an insight: one statistic,
;; one rule of thumb or one forecast about the learner's own learning, as a
;; number with a few words.  It stays for a while, then another comes.  The
;; mouse on it says what is behind it, a click shows that in full (with a
;; figure where one helps), the right click has everything else: why this
;; one, ask the tutor about it, more or fewer like it, keep it there.
;;
;; There are two sources, as with the tips:
;;
;; - Horizon's own, small programs over the numbers Horizon has
;;   (`horizon-insight-define').  They need no model.
;; - The agent's.  The agent that makes the tips makes these too, in the
;;   same conversation: it reads the numbers and the log with its tools,
;;   reckons with a calculator rather than in its head, and queues what it
;;   finds worth saying.  It is told what the learner did with each.
;;
;; Every number comes from `horizon-insight-facts', worked out of the log
;; and the learner's state and kept until one of them changes.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)
(require 'horizon-course)
(require 'horizon-fsrs)
(require 'horizon-tips)

(declare-function horizon-points-report "horizon-points")
(declare-function horizon-session--concept-name "horizon-session")
(declare-function horizon-ask "horizon-ask")
(declare-function horizon-ask-menu "horizon-ask")
(declare-function horizon-views--show "horizon-views")
(declare-function horizon-settings "horizon-views")
(declare-function horizon-ui-put-node "horizon-ui-view")
(declare-function horizon-ui-check "horizon-ui")
(declare-function horizon-ui-read-json "horizon-ui")
(declare-function horizon-ui-markup "horizon-ui-draw")
(declare-function gptel-make-tool "gptel")
(declare-function calc-eval "calc")
(declare-function strata-timeline "strata")
(defvar horizon-ui-host)
(defvar horizon-ui--index)
(defvar horizon-home-buffer)
(defvar horizon-gamification)

(defcustom horizon-insight-seconds 75
  "How long one of Horizon's own insights stays before another comes, in seconds."
  :type 'integer :group 'horizon)

(defcustom horizon-insight-enough 2
  "The agent is asked for insights when fewer than this many of its own wait."
  :type 'integer :group 'horizon)

(defconst horizon-insight--node-id "horizon-insight" "The name of the part an insight stands in.")

(defvar horizon-insight--queue nil "The agent's insights that wait, the next first; each a plist.")
(defvar horizon-insight--current nil "The insight that is shown, a plist with :shown, or nil.")
(defvar horizon-insight--timer nil "The timer that brings the next insight.")
(defvar horizon-insight--count 0 "How many insights the agent made in this Emacs: their names come of it.")
(defvar horizon-insight--last nil "When which of Horizon's own was last shown: an alist of name to time.")
(defvar horizon-insight--hover nil "Since when the mouse is on the insight, or nil.")
(defvar horizon-insight--reactions nil "What the learner did with insights since the agent's last turn.")

(defun horizon-insight-on-p ()
  "Non-nil if insights are shown."
  (not (eq (horizon-pref :insights) 'off)))

;;;; The numbers

(defvar horizon-insight--facts nil "What `horizon-insight-facts' gave last: (STAMP . FACTS).")

(defun horizon-insight--median (numbers)
  "The middle of NUMBERS, or nil where there are none."
  (when numbers
    (let* ((sorted (sort (copy-sequence numbers) #'<)) (n (length sorted)))
      (if (cl-oddp n) (nth (/ n 2) sorted)
        (/ (+ (nth (1- (/ n 2)) sorted) (nth (/ n 2) sorted)) 2.0)))))

(defun horizon-insight--sum (days key)
  "The sum of KEY over DAYS, a list of plists."
  (apply #'+ (mapcar (lambda (day) (or (plist-get day key) 0)) days)))

(defun horizon-insight--work-out (&optional now)
  "The numbers behind the insights as they stand at NOW (so without); a plist.
See `horizon-insight-numbers-words' for what is in it."
  (let* ((now (or now (float-time)))
         (today (horizon-day now))
         (report (ignore-errors (require 'horizon-points) (horizon-points-report today)))
         (table (make-hash-table :test #'equal))
         (hours (make-vector 24 nil))
         (concepts (make-hash-table :test #'equal))
         (parts (make-hash-table :test #'eq))
         (answers-all 0) (asked 0) took written)
    (dotimes (hour 24) (aset hours hour (cons 0 0)))
    (cl-flet ((add (time key amount)
                (let ((day (horizon-day time)))
                  (puthash day (plist-put (gethash day table) key
                                          (+ amount (or (plist-get (gethash day table) key) 0)))
                           table))))
      (dolist (event (ignore-errors (horizon-log-events)))
        (let ((time (plist-get event :time)) (old (- now (* 28 86400))))
          (when (numberp time)
            (pcase (plist-get event :what)
              ('answer
               (cl-incf answers-all)
               (add time :answers 1)
               (when (plist-get event :first)
                 (let ((right (if (>= (or (plist-get event :credit) 0) 1) 1 0)))
                   (add time :firsts 1)
                   (add time :right right)
                   (add time :hints (or (plist-get event :hints) 0))
                   (when (> time old)
                     (let ((cell (aref hours (string-to-number (format-time-string "%H" time)))))
                       (cl-incf (car cell)) (cl-incf (cdr cell) right))
                     (when (numberp (plist-get event :seconds)) (push (plist-get event :seconds) took))
                     (when-let* ((concept (plist-get event :concept)))
                       (let ((cell (or (gethash concept concepts)
                                       (puthash concept (list (plist-get event :course) 0 0) concepts))))
                         (cl-incf (nth 1 cell)) (cl-incf (nth 2 cell) right)))
                     (when-let* ((part (plist-get event :part)))
                       (let ((cell (or (gethash part parts) (puthash part (list 0 0) parts))))
                         (cl-incf (nth 0 cell)) (cl-incf (nth 1 cell) right)))))))
              ('lesson (add time :lessons 1) (add time :seconds (or (plist-get event :seconds) 0)))
              ('review (add time :reviews 1) (add time :seconds (or (plist-get event :seconds) 0)))
              ('asked (when (> time (- now (* 7 86400))) (cl-incf asked)))
              ('request
               (when (and (plist-get event :ok) (numberp (plist-get event :seconds))
                          (string-match-p "lesson" (format "%s" (plist-get event :purpose))))
                 (push (plist-get event :seconds) written))))))))
    (dolist (row (plist-get report :days))
      (puthash (car row) (plist-put (gethash (car row) table) :points (nth 1 row)) table))
    (let* ((days (nreverse
                  (cl-loop with day = today repeat 28
                           collect (append (list :day day) (gethash day table))
                           do (setq day (horizon--day-before day)))))
           (all 0) (due 0) (recall 0.0) (recalled 0) tiers
           (ahead (make-list 14 0))
           ;; The end of the learner's day, in seconds.
           (end (pcase-let ((`(,y ,m ,d) (mapcar #'string-to-number (split-string today "-"))))
                  (+ (float-time (encode-time 0 0 0 (1+ d) m y)) (* 3600 horizon-day-starts)))))
      (maphash
       (lambda (_id memory)
         (cl-incf all)
         (let ((at (or (plist-get memory :due) 0)))
           (when (<= at now) (cl-incf due))
           (let ((index (if (<= at end) 0 (1+ (floor (- at end) 86400)))))
             (when (< index 14) (cl-incf (nth index ahead)))))
         (when-let* ((s (plist-get memory :s)) (last (plist-get memory :last)))
           (cl-incf recalled)
           (cl-incf recall (horizon-fsrs-recall (/ (max 0.0 (- now last)) 86400.0) s)))
         (cl-incf (alist-get (horizon-fsrs-tier memory) tiers 0)))
       (plist-get (horizon-state) :memories))
      (list :today today :now now
            :xp (or (plist-get report :xp) 0) :level (or (plist-get report :level) (horizon-level 0))
            :pace (or (plist-get report :pace) 0) :to-next (plist-get report :to-next)
            :streak (or (plist-get report :streak) 0) :longest (or (plist-get report :longest) 0)
            :days days :week (last days 7) :before (seq-take (last days 14) 7)
            :answers-all answers-all :asked asked
            :hours (append hours nil)
            :concepts (let (out)
                        (maphash (lambda (id cell) (push (cons id cell) out)) concepts)
                        (sort out (lambda (a b) (< (/ (float (nth 3 a)) (max 1 (nth 2 a)))
                                                   (/ (float (nth 3 b)) (max 1 (nth 2 b)))))))
            :parts (let (out) (maphash (lambda (part cell) (push (cons part cell) out)) parts) out)
            :took (horizon-insight--median took) :took-of (length took)
            :written (horizon-insight--median written) :written-of (length written)
            :memories (list :all all :due due :ahead ahead :tiers tiers
                            :recall (and (> recalled 0) (/ recall recalled)) :recall-of recalled)
            :courses
            (mapcar
             (lambda (course)
               (let* ((lessons (horizon-course-lessons course))
                      (times (delq nil (mapcar (lambda (lesson) (horizon-lesson-done-p course lesson)) lessons))))
                 (list :title (plist-get course :title) :id (plist-get course :id)
                       :all (length lessons) :done (length times)
                       :recent (cl-count-if (lambda (time) (and (numberp time) (> time (- now (* 14 86400)))))
                                            times))))
             (ignore-errors (horizon-courses)))))))

(defun horizon-insight-facts ()
  "The numbers behind the insights, a plist.
They are worked out anew when the log or the learner's state changed."
  (let ((stamp (list (horizon-day) (floor (float-time) 300)
                     (file-attribute-modification-time (file-attributes (horizon--log-file)))
                     (plist-get (horizon-state) :xp)
                     (hash-table-count (plist-get (horizon-state) :memories)))))
    (if (equal stamp (car horizon-insight--facts)) (cdr horizon-insight--facts)
      (cdr (setq horizon-insight--facts (cons stamp (horizon-insight--work-out)))))))

(defun horizon-insight--rate (right of)
  "RIGHT of OF as a whole per cent, or nil where OF is nothing."
  (and of (> of 0) (round (* 100.0 right) of)))

(defun horizon-insight--concept-name (concept)
  "What CONCEPT, an entry of the facts, is called."
  (or (and (fboundp 'horizon-session--concept-name)
           (ignore-errors (horizon-session--concept-name (car concept) (nth 1 concept))))
      (format "%s" (car concept))))

(defun horizon-insight--in-days (days)
  "DAYS from now, as one says it."
  (pcase days (0 "today") (1 "tomorrow") (_ (format "in %d days" days))))

(defun horizon-insight--date (days)
  "The date DAYS from now, as 14 Jan."
  (let ((system-time-locale "C"))
    (string-trim (format-time-string "%e %b" (time-add nil (* 86400 days))))))

(defun horizon-insight--span (seconds)
  "SECONDS as a time one reads: 48 s, 12 min, 1 h 5 min."
  (let ((seconds (round seconds)))
    (cond ((< seconds 90) (format "%d s" seconds))
          ((< seconds 3600) (format "%d min" (round seconds 60.0)))
          (t (format "%d h %d min" (/ seconds 3600) (round (mod seconds 3600) 60.0))))))

(defun horizon-insight-spark (numbers)
  "NUMBERS as a small line of bars, one sign each.
Nil where there are fewer than two."
  (when (and (cdr numbers) (cl-every #'numberp numbers))
    (let* ((low (apply #'min numbers)) (high (apply #'max numbers))
           (span (max 1e-9 (- high (min 0 low)))))
      (mapconcat (lambda (n) (string (aref "▁▂▃▄▅▆▇█" (min 7 (floor (* 8 (/ (- n (min 0 low)) (float span))))))))
                 numbers ""))))

(defun horizon-insight-numbers-words ()
  "The numbers behind the insights, as text.
It is what the agent is given, and what the learner is shown."
  (let* ((f (horizon-insight-facts))
         (week (plist-get f :week)) (before (plist-get f :before))
         (memories (plist-get f :memories))
         (level (plist-get f :level)))
    (cl-flet ((row (label days)
                (format "%s: %d answers, %d first tries, %d of them right, %d hints, %d lessons, %d reviews, %d points, %s in lessons and reviews"
                        label (horizon-insight--sum days :answers) (horizon-insight--sum days :firsts)
                        (horizon-insight--sum days :right) (horizon-insight--sum days :hints)
                        (horizon-insight--sum days :lessons) (horizon-insight--sum days :reviews)
                        (horizon-insight--sum days :points)
                        (horizon-insight--span (horizon-insight--sum days :seconds)))))
      (string-join
       (delq nil
             (list
              (format "The learner's day is %s (a day begins at %d o'clock). It is %s now."
                      (plist-get f :today) horizon-day-starts
                      (let ((system-time-locale "C")) (format-time-string "%A, %F %H:%M")))
              (format "Points: %d. Level %d, %d of %d points into it. Pace of the last 14 days: %.1f points a day%s."
                      (plist-get f :xp) (car level) (nth 1 level) (nth 2 level) (plist-get f :pace)
                      (if (plist-get f :to-next) (format "; the next level in %d days at that pace" (plist-get f :to-next)) ""))
              (format "How much of a game is shown: %s. Days in a row: %d now, %d at most."
                      (if (boundp 'horizon-gamification) horizon-gamification "minimal")
                      (plist-get f :streak) (plist-get f :longest))
              (row "The last 7 days" week)
              (row "The 7 days before" before)
              (format "Answers ever: %d. Questions to the tutor in 7 days: %d." (plist-get f :answers-all) (plist-get f :asked))
              "Day by day, the last 28 (day: answers, right at first try of first tries, points, seconds):"
              (mapconcat (lambda (day)
                           (format "  %s: %d, %d of %d, %d, %d" (plist-get day :day) (or (plist-get day :answers) 0)
                                   (or (plist-get day :right) 0) (or (plist-get day :firsts) 0)
                                   (or (plist-get day :points) 0) (or (plist-get day :seconds) 0)))
                         (seq-filter (lambda (day) (cddr day)) (plist-get f :days)) "\n")
              (let ((hours (cl-loop for cell in (plist-get f :hours) for hour from 0
                                    when (> (car cell) 0)
                                    collect (format "%d h: %d of %d" hour (cdr cell) (car cell)))))
                (and hours (concat "Right at first try by hour of the day (28 days): " (string-join hours "; ") ".")))
              (when (plist-get f :concepts)
                (concat "Right at first try by concept (28 days), the weakest first:\n"
                        (mapconcat (lambda (concept)
                                     (format "  %s: %d of %d" (horizon-insight--concept-name concept)
                                             (nth 3 concept) (nth 2 concept)))
                                   (seq-take (plist-get f :concepts) 30) "\n")))
              (when (plist-get f :parts)
                (concat "Right at first try by kind of exercise (28 days): "
                        (mapconcat (lambda (part) (format "%s %d of %d" (car part) (nth 2 part) (nth 1 part)))
                                   (plist-get f :parts) "; ")
                        "."))
              (when (plist-get f :took)
                (format "A first answer takes %d s in the middle (of %d)." (round (plist-get f :took)) (plist-get f :took-of)))
              (when (plist-get f :written)
                (format "A lesson is written in %d s in the middle (of %d requests)."
                        (round (plist-get f :written)) (plist-get f :written-of)))
              (format "Remembered for review: %d, due now: %d. Due day by day from today, 14 days: %s.%s%s"
                      (plist-get memories :all) (plist-get memories :due)
                      (mapconcat #'number-to-string (plist-get memories :ahead) " ")
                      (if (plist-get memories :recall)
                          (format " The chance to recall one of them now, on average: %d %% (aim: %d %%)."
                                  (round (* 100 (plist-get memories :recall))) (round (* 100 horizon-fsrs-retention)))
                        "")
                      (if (plist-get memories :tiers)
                          (format " By how settled: %s."
                                  (mapconcat (lambda (tier) (format "%s %d" (car tier) (cdr tier)))
                                             (plist-get memories :tiers) ", "))
                        ""))
              (when (plist-get f :courses)
                (concat "Courses (lessons done of all; done in the last 14 days):\n"
                        (mapconcat (lambda (course)
                                     (format "  %s: %d of %d; %d" (plist-get course :title) (plist-get course :done)
                                             (plist-get course :all) (plist-get course :recent)))
                                   (plist-get f :courses) "\n")))))
       "\n"))))

;;;; Horizon's own insights

(defvar horizon-insight-own nil
  "The insights that come with Horizon and your own: (NAME . PLIST), in order.
Made by `horizon-insight-define'.")

(defmacro horizon-insight-define (name &rest plist)
  "Define the insight NAME, a symbol, by the forms of PLIST.
:kind     `statistic' (what was), `heuristic' (what it suggests) or
          `forecast' (what will be); not a form.
:when     when it can be said: nil, a number (how much it matters), or
          non-nil.
:label    what the number is, up to about 28 characters.
:value    the number or a few words, shown large.
:note     a few words under it.
:details  what is behind it, in sentences, for the mouse and the window.
:why      why it is worth saying, in a few words.
:spark    numbers for a small line of bars before the note, or nil.
:figure   a part of the library that shows it in full, or nil.
:action   what can be done about it, a list (KIND TARGET) as for a tip.
All but :kind are forms, evaluated when the insight is wanted.  They see the
numbers as `f' (`horizon-insight-facts'), and those after :when see what it
gave as `it'."
  (declare (indent 1))
  (cl-flet ((form (key) `(lambda (f it) (ignore f it) ,(plist-get plist key))))
    `(horizon-insight-own-put
      ',name
      (list :kind ',(or (plist-get plist :kind) 'statistic)
            :when (lambda (f) (ignore f) ,(if (plist-member plist :when) (plist-get plist :when) t))
            :label ,(form :label) :value ,(form :value) :note ,(form :note)
            :details ,(form :details) :why ,(form :why) :spark ,(form :spark)
            :figure ,(form :figure) :action ,(form :action)))))

(defun horizon-insight-own-put (name insight)
  "Let NAME be INSIGHT, in the place it had if there was one of that name."
  (if-let* ((cell (assq name horizon-insight-own)))
      (setcdr cell insight)
    (setq horizon-insight-own (append horizon-insight-own (list (cons name insight)))))
  name)

(defun horizon-insight--own-make (name &optional facts)
  "The insight NAME of Horizon's own as it stands now, or nil if it does not fit.
With FACTS, of those numbers."
  (when-let* ((own (alist-get name horizon-insight-own))
              (f (or facts (horizon-insight-facts)))
              (it (ignore-errors (funcall (plist-get own :when) f))))
    (cl-flet ((get (key) (ignore-errors (funcall (plist-get own key) f it))))
      (when-let* ((label (get :label)) (value (get :value)))
        (list :id (format "own-%s" name) :own t :own-name name
              :weight (if (numberp it) it 1)
              :kind (plist-get own :kind) :label label :value value
              :note (get :note) :details (get :details) :why (get :why)
              :spark (get :spark)
              :figure (when-let* ((figure (get :figure))) (car (ignore-errors (horizon-ui-check figure))))
              :action (when-let* ((action (get :action)))
                        (car (horizon-tips--action (car action) (cadr action))))
              :seconds horizon-insight-seconds)))))

(defun horizon-insight--own-next ()
  "The one of Horizon's own to show next: the one longest not shown that fits.
One that presses (8 or more) and was not shown in the last hour goes first."
  (let* ((f (horizon-insight-facts))
         (never (horizon-pref :insights-never))
         (now (float-time))
         (fitting (delq nil (mapcar (lambda (own)
                                      (and (not (memq (car own) never))
                                           (horizon-insight--own-make (car own) f)))
                                    horizon-insight-own))))
    (cl-flet ((last (insight) (alist-get (plist-get insight :own-name) horizon-insight--last 0)))
      (car (sort fitting
                 (lambda (a b)
                   (let ((pa (and (>= (plist-get a :weight) 8) (> (- now (last a)) 3600)))
                         (pb (and (>= (plist-get b :weight) 8) (> (- now (last b)) 3600))))
                     (cond ((and pa (not pb)) t)
                           ((and pb (not pa)) nil)
                           ((/= (last a) (last b)) (< (last a) (last b)))
                           (t (> (plist-get a :weight) (plist-get b :weight)))))))))))

(defun horizon-insight--game-p ()
  "Non-nil if points and level are shown."
  (not (eq (bound-and-true-p horizon-gamification) 'off)))

(defun horizon-insight--chart (title labels values &optional kind)
  "A chart of VALUES over LABELS under TITLE.
KIND is bar (so without), line or area."
  `(:type chart :props (:title ,title :kind ,(or kind 'bar) :labels ,labels
                        :series ((:name ,title :values ,values)))))

(defun horizon-insight--day-labels (days)
  "The days of DAYS, plists with :day, as short labels."
  (mapcar (lambda (day) (substring (plist-get day :day) 8)) days))

(horizon-insight-define nothing-yet
  :when (and (zerop (plist-get f :answers-all)) 9)
  :label "Your numbers"
  :value "none yet"
  :note "a first lesson starts them"
  :details "Here stands, in turn, something the numbers of your learning say: how it went, what that suggests, what is to be expected. There is nothing to count yet."
  :why "nothing was answered so far")

(horizon-insight-define next-level
  :kind forecast
  :when (and (horizon-insight--game-p) (plist-get f :to-next) 5)
  :label (format "Level %d" (1+ (car (plist-get f :level))))
  :value (horizon-insight--in-days (plist-get f :to-next))
  :note (format "at %.0f points a day" (plist-get f :pace))
  :spark (mapcar (lambda (day) (or (plist-get day :points) 0)) (last (plist-get f :days) 14))
  :details (let ((level (plist-get f :level)))
             (format "%d points are missing to level %d. The last 14 days brought %.0f a day; at that pace it is reached %s, on %s. A lesson gives 20 points, a right answer 10."
                     (- (nth 2 level) (nth 1 level)) (1+ (car level)) (plist-get f :pace)
                     (horizon-insight--in-days (plist-get f :to-next)) (horizon-insight--date (plist-get f :to-next))))
  :why "the pace of the last two weeks says when"
  :figure (let ((days (last (plist-get f :days) 14)))
            (horizon-insight--chart "Points a day" (horizon-insight--day-labels days)
                                    (mapcar (lambda (day) (or (plist-get day :points) 0)) days)))
  :action '(go "points"))

(horizon-insight-define level-rests
  :kind heuristic
  :when (and (horizon-insight--game-p) (> (plist-get f :xp) 0) (zerop (plist-get f :pace)) 4)
  :label (format "To level %d" (1+ (car (plist-get f :level))))
  :value (let ((level (plist-get f :level))) (format "%d points" (- (nth 2 level) (nth 1 level))))
  :note "none came in two weeks"
  :details "A lesson gives 20 points, a right answer 10, a review counts too. One lesson today and the forecast is back."
  :why "no points in the last 14 days"
  :action '(go "points"))

(horizon-insight-define first-try
  :when (and (>= (horizon-insight--sum (plist-get f :week) :firsts) 5) 4)
  :label "Right at the first try"
  :value (format "%d %%" (horizon-insight--rate (horizon-insight--sum (plist-get f :week) :right)
                                                (horizon-insight--sum (plist-get f :week) :firsts)))
  :note (let ((before (horizon-insight--rate (horizon-insight--sum (plist-get f :before) :right)
                                             (horizon-insight--sum (plist-get f :before) :firsts))))
          (if before (format "7 days; %d %% the week before" before)
            (format "of %d exercises in 7 days" (horizon-insight--sum (plist-get f :week) :firsts))))
  :spark (delq nil (mapcar (lambda (day) (horizon-insight--rate (or (plist-get day :right) 0) (plist-get day :firsts)))
                           (last (plist-get f :days) 14)))
  :details "Of the exercises of the last seven days, the part you got right without a second try. Around 80 to 90 % is where learning goes best: lower, and the lessons are too hard; much higher, and they could ask more of you."
  :why "it says whether the lessons fit"
  :figure (let ((days (seq-filter (lambda (day) (plist-get day :firsts)) (plist-get f :days))))
            (horizon-insight--chart "Right at the first try, %" (horizon-insight--day-labels days)
                                    (mapcar (lambda (day) (horizon-insight--rate (or (plist-get day :right) 0)
                                                                                 (plist-get day :firsts)))
                                            days)
                                    'line))
  :action '(go "analytics"))

(horizon-insight-define too-easy
  :kind heuristic
  :when (let ((firsts (horizon-insight--sum (plist-get f :week) :firsts)))
          (and (>= firsts 12)
               (>= (horizon-insight--rate (horizon-insight--sum (plist-get f :week) :right) firsts) 97)
               6))
  :label "The lessons may be too easy"
  :value (format "%d of %d" (horizon-insight--sum (plist-get f :week) :right)
                 (horizon-insight--sum (plist-get f :week) :firsts))
  :note "right at once, 7 days"
  :details "Nearly everything was right at the first try. What is learnt best costs a little effort: a lesson can be made anew with what you say, such as \"harder, fewer hints\"."
  :why "almost no first try missed in a week")

(horizon-insight-define too-hard
  :kind heuristic
  :when (let ((firsts (horizon-insight--sum (plist-get f :week) :firsts)))
          (and (>= firsts 8)
               (< (horizon-insight--rate (horizon-insight--sum (plist-get f :week) :right) firsts) 60)
               8))
  :label "The lessons may be too hard"
  :value (format "%d of %d" (horizon-insight--sum (plist-get f :week) :right)
                 (horizon-insight--sum (plist-get f :week) :firsts))
  :note "right at once, 7 days"
  :details "Fewer than six in ten first tries were right. That is more struggle than helps: a lesson can be made anew with what you say, such as \"smaller steps, more examples\", and the tutor can be asked at every step."
  :why "most first tries missed in a week")

(horizon-insight-define answers-week
  :when (and (> (horizon-insight--sum (plist-get f :week) :answers) 0) 3)
  :label "Answers in 7 days"
  :value (horizon-insight--sum (plist-get f :week) :answers)
  :note (let ((before (horizon-insight--sum (plist-get f :before) :answers)))
          (if (> before 0) (format "%d the week before" before)
            (format "on %d days" (cl-count-if (lambda (day) (plist-get day :answers)) (plist-get f :week)))))
  :spark (mapcar (lambda (day) (or (plist-get day :answers) 0)) (last (plist-get f :days) 14))
  :details "Every answer you gave in a lesson or a review, first tries and second ones. The bars are the last 14 days."
  :why "how much was done, against the week before"
  :figure (let ((days (last (plist-get f :days) 14)))
            (horizon-insight--chart "Answers a day" (horizon-insight--day-labels days)
                                    (mapcar (lambda (day) (or (plist-get day :answers) 0)) days)))
  :action '(go "timeline"))

(horizon-insight-define time-week
  :when (and (>= (horizon-insight--sum (plist-get f :week) :seconds) 120) 3)
  :label "In lessons, 7 days"
  :value (horizon-insight--span (horizon-insight--sum (plist-get f :week) :seconds))
  :note (let ((days (cl-count-if (lambda (day) (plist-get day :seconds)) (plist-get f :week))))
          (format "%s a day, on %d day%s"
                  (horizon-insight--span (/ (horizon-insight--sum (plist-get f :week) :seconds) (max 1 days)))
                  days (if (= days 1) "" "s")))
  :spark (mapcar (lambda (day) (or (plist-get day :seconds) 0)) (last (plist-get f :days) 14))
  :details "The time from the first step of a lesson or a review to its end, added up. Short and often holds better than long and seldom."
  :why "how much time went into it")

(horizon-insight-define best-hour
  :kind heuristic
  :when (let* ((hours (plist-get f :hours))
               (all (apply #'+ (mapcar #'car hours)))
               (right (apply #'+ (mapcar #'cdr hours)))
               (best (car (sort (seq-filter (lambda (cell) (>= (cadr cell) 6))
                                            (cl-loop for cell in hours for hour from 0
                                                     collect (list hour (car cell) (cdr cell))))
                                (lambda (a b) (> (/ (float (nth 2 a)) (nth 1 a)) (/ (float (nth 2 b)) (nth 1 b))))))))
          (and best (>= all 20)
               (>= (- (horizon-insight--rate (nth 2 best) (nth 1 best)) (horizon-insight--rate right all)) 8)
               (list best (horizon-insight--rate right all))))
  :label "Your best hour"
  :value (format "%d o'clock" (car (car it)))
  :note (format "%d %% right, %d %% overall" (horizon-insight--rate (nth 2 (car it)) (nth 1 (car it))) (cadr it))
  :details (format "Of the %d exercises you began between %d and %d o'clock in the last four weeks, %d were right at the first try. Over all hours it is %d %%. A few dozen answers are not many: take it as a hint, not as a law."
                   (nth 1 (car it)) (car (car it)) (1+ (car (car it))) (nth 2 (car it)) (cadr it))
  :why "one hour of the day stands out"
  :figure (let ((hours (cl-loop for cell in (plist-get f :hours) for hour from 0
                                when (> (car cell) 0) collect (cons hour cell))))
            (horizon-insight--chart "Right at the first try by hour, %"
                                    (mapcar (lambda (hour) (number-to-string (car hour))) hours)
                                    (mapcar (lambda (hour) (horizon-insight--rate (cddr hour) (cadr hour))) hours))))

(horizon-insight-define busiest-hour
  :when (let ((all (apply #'+ (mapcar #'car (plist-get f :hours))))) (and (>= all 10) 2))
  :label "Most is done at"
  :value (let ((counts (mapcar #'car (plist-get f :hours))))
           (format "%d o'clock" (cl-position (apply #'max counts) counts)))
  :note (let ((counts (mapcar #'car (plist-get f :hours))))
          (format "%d of %d exercises, 4 weeks" (apply #'max counts) (apply #'+ counts)))
  :spark (mapcar #'car (seq-subseq (plist-get f :hours) 6 24))
  :details "The hour of the day in which you began the most exercises in the last four weeks. The bars go from 6 in the morning to midnight."
  :why "when learning happens")

(horizon-insight-define weakest-concept
  :kind heuristic
  :when (let ((concept (cl-find-if (lambda (concept) (>= (nth 2 concept) 4)) (plist-get f :concepts))))
          (and concept (< (horizon-insight--rate (nth 3 concept) (nth 2 concept)) 70) (list concept 6)))
  :label "Worth another look"
  :value (truncate-string-to-width (horizon-insight--concept-name (car it)) 24 nil nil "…")
  :note (format "%d of %d right at once" (nth 3 (car it)) (nth 2 (car it)))
  :details (format "Of all concepts with four exercises or more in the last four weeks, \"%s\" went worst at the first try. The map of concepts shows where it belongs; a right click on it there offers to practise it."
                   (horizon-insight--concept-name (car it)))
  :why "one concept goes worse than the others"
  :action '(go "map"))

(horizon-insight-define strongest-concept
  :when (let ((concept (cl-find-if (lambda (concept) (>= (nth 2 concept) 4)) (reverse (plist-get f :concepts)))))
          (and concept (cdr (plist-get f :concepts))
               (>= (horizon-insight--rate (nth 3 concept) (nth 2 concept)) 90) (list concept 2)))
  :label "Sits best"
  :value (truncate-string-to-width (horizon-insight--concept-name (car it)) 24 nil nil "…")
  :note (format "%d of %d right at once" (nth 3 (car it)) (nth 2 (car it)))
  :details (format "Of all concepts with four exercises or more in the last four weeks, \"%s\" went best at the first try."
                   (horizon-insight--concept-name (car it)))
  :why "one concept goes better than the others"
  :action '(go "map"))

(horizon-insight-define hardest-kind
  :kind heuristic
  :when (let* ((parts (seq-filter (lambda (part) (>= (nth 1 part) 5)) (plist-get f :parts)))
               (all (apply #'+ (mapcar #'cadr parts)))
               (right (apply #'+ (mapcar #'caddr parts)))
               (worst (car (sort (copy-sequence parts)
                                 (lambda (a b) (< (/ (float (nth 2 a)) (nth 1 a)) (/ (float (nth 2 b)) (nth 1 b))))))))
          (and (cdr parts)
               (>= (- (horizon-insight--rate right all) (horizon-insight--rate (nth 2 worst) (nth 1 worst))) 15)
               (list worst (horizon-insight--rate right all))))
  :label "The hardest kind of exercise"
  :value (format "%s" (car (car it)))
  :note (format "%d %% right, %d %% overall"
                (horizon-insight--rate (nth 2 (car it)) (nth 1 (car it))) (cadr it))
  :details (format "Exercises of the kind \"%s\" went right at the first try %d times of %d in four weeks, clearly below the others. The gallery of parts shows what the kind is; a lesson can be made anew with more or fewer of it."
                   (car (car it)) (nth 2 (car it)) (nth 1 (car it)))
  :why "one kind of exercise goes worse than the others"
  :action '(go "parts"))

(horizon-insight-define hints
  :when (and (>= (horizon-insight--sum (plist-get f :week) :firsts) 5) 2)
  :label "Hints taken"
  :value (let ((hints (horizon-insight--sum (plist-get f :week) :hints)))
           (if (zerop hints) "none" hints))
  :note (format "in %d exercises, 7 days" (horizon-insight--sum (plist-get f :week) :firsts))
  :details "How often a hint was opened before the first answer. None at all with nearly everything right can mean the lessons ask too little; many can mean the steps are too large."
  :why "hints say how hard it felt")

(horizon-insight-define answer-time
  :when (and (plist-get f :took) (>= (plist-get f :took-of) 8) 2)
  :label "A typical answer takes"
  :value (horizon-insight--span (plist-get f :took))
  :note (format "the middle of %d, 4 weeks" (plist-get f :took-of))
  :details "From the moment a step is shown to your first answer: half of your answers were faster, half slower."
  :why "how long a step takes")

(horizon-insight-define due-tomorrow
  :kind forecast
  :when (let ((ahead (plist-get (plist-get f :memories) :ahead)))
          (and (> (+ (nth 0 ahead) (nth 1 ahead)) 0) 5))
  :label "Due by tomorrow night"
  :value (let ((ahead (plist-get (plist-get f :memories) :ahead))) (+ (nth 0 ahead) (nth 1 ahead)))
  :note (let ((due (plist-get (plist-get f :memories) :due)))
          (if (> due 0) (format "%d of them now" due) "none of them yet"))
  :spark (plist-get (plist-get f :memories) :ahead)
  :details "What comes up for review until the end of tomorrow, if nothing is reviewed before. Each thing is due on the day the chance to recall it has fallen to the aim. The bars are the next 14 days."
  :why "what is coming for review"
  :figure (horizon-insight--chart "Due for review, the next 14 days"
                                  (cl-loop for n below 14 collect (if (zerop n) "today" (format "+%d" n)))
                                  (plist-get (plist-get f :memories) :ahead))
  :action (and (> (plist-get (plist-get f :memories) :due) 0) '(command horizon-review)))

(horizon-insight-define reviews-week
  :kind forecast
  :when (let ((week (seq-take (plist-get (plist-get f :memories) :ahead) 7)))
          (and (>= (apply #'+ week) 3) 3))
  :label "Reviews, the next 7 days"
  :value (apply #'+ (seq-take (plist-get (plist-get f :memories) :ahead) 7))
  :note (let* ((week (seq-take (plist-get (plist-get f :memories) :ahead) 7))
               (most (cl-position (apply #'max week) week)))
          (format "most %s: %d" (horizon-insight--in-days most) (nth most week)))
  :spark (seq-take (plist-get (plist-get f :memories) :ahead) 7)
  :details "How many things come up for review in the next seven days as the plan stands. Reviewing a little every day flattens the peak."
  :why "the load of the coming week"
  :figure (horizon-insight--chart "Due for review, the next 14 days"
                                  (cl-loop for n below 14 collect (if (zerop n) "today" (format "+%d" n)))
                                  (plist-get (plist-get f :memories) :ahead)))

(horizon-insight-define recall-now
  :kind forecast
  :when (let ((memories (plist-get f :memories)))
          (and (plist-get memories :recall) (>= (plist-get memories :recall-of) 5) 3))
  :label "You would recall now"
  :value (format "%d %%" (round (* 100 (plist-get (plist-get f :memories) :recall))))
  :note (format "of %d things; aim %d %%" (plist-get (plist-get f :memories) :recall-of)
                (round (* 100 horizon-fsrs-retention)))
  :details "The chance to recall each thing you have reviewed, as the model of memory reckons it from when you last saw it and how well it held, averaged. Reviews are planned so that it does not fall below the aim; what is overdue pulls it down."
  :why "what the reviews are for")

(horizon-insight-define settled
  :when (let ((all (plist-get (plist-get f :memories) :all))) (and (>= all 5) 2))
  :label "Holding a week or longer"
  :value (let ((tiers (plist-get (plist-get f :memories) :tiers)))
           (+ (alist-get 'rooted tiers 0) (alist-get 'seasoned tiers 0) (alist-get 'evergreen tiers 0)))
  :note (format "of %d things remembered" (plist-get (plist-get f :memories) :all))
  :details "The things whose memory holds for seven days or more before the chance to recall them falls to the aim. Each right review makes it hold longer."
  :why "how much has taken root")

(horizon-insight-define course-done
  :kind forecast
  :when (let ((course (car (sort (seq-filter (lambda (course)
                                               (and (< 0 (plist-get course :done) (plist-get course :all))
                                                    (> (plist-get course :recent) 0)))
                                             (plist-get f :courses))
                                 (lambda (a b) (> (plist-get a :recent) (plist-get b :recent)))))))
          (and course (list course 5)))
  :label (truncate-string-to-width (plist-get (car it) :title) 28 nil nil "…")
  :value (let* ((course (car it))
                (days (ceiling (* 14.0 (- (plist-get course :all) (plist-get course :done)))
                               (plist-get course :recent))))
           (format "done by %s" (horizon-insight--date days)))
  :note (format "%d to go, %s a week" (- (plist-get (car it) :all) (plist-get (car it) :done))
                (horizon-ui-number (/ (plist-get (car it) :recent) 2.0)))
  :details (format "%d of %d lessons are done, %d of them in the last 14 days. At that pace the last one is finished on the day shown."
                   (plist-get (car it) :done) (plist-get (car it) :all) (plist-get (car it) :recent))
  :why "the pace of the last two weeks says when")

(horizon-insight-define course-rests
  :kind heuristic
  :when (let ((course (cl-find-if (lambda (course)
                                    (and (< 0 (plist-get course :done) (plist-get course :all))
                                         (zerop (plist-get course :recent))))
                                  (plist-get f :courses))))
          (and course (list course 4)))
  :label (truncate-string-to-width (plist-get (car it) :title) 28 nil nil "…")
  :value (format "%d of %d" (plist-get (car it) :done) (plist-get (car it) :all))
  :note "lessons; none in two weeks"
  :details "A course that was begun and has rested for two weeks. What was learnt in it fades unless it is reviewed; its next lesson is on its card."
  :why "a course that was begun rests")

(horizon-insight-define longest-row
  :kind forecast
  :when (and (horizon-streaks-p) (> (plist-get f :streak) 0)
             (> (plist-get f :longest) (plist-get f :streak)) 3)
  :label "Your longest row of days"
  :value (horizon-insight--in-days (- (plist-get f :longest) (plist-get f :streak)))
  :note (format "matched: %d now, %d then" (plist-get f :streak) (plist-get f :longest))
  :details "If something is done here on each day from now, the row of days is as long as your longest on the day shown."
  :why "the longest row is within reach"
  :action '(go "points"))

(horizon-insight-define days-here
  :when (and (> (plist-get f :answers-all) 0)
             (cl-some (lambda (day) (plist-get day :answers)) (plist-get f :days)) 2)
  :label "Days here, of the last 28"
  :value (cl-count-if (lambda (day) (or (plist-get day :answers) (plist-get day :lessons) (plist-get day :reviews)))
                      (plist-get f :days))
  :note "each bar a day"
  :spark (mapcar (lambda (day) (or (plist-get day :answers) 0)) (plist-get f :days))
  :details "The days of the last four weeks on which you answered something. The bars are the answers of each day, the oldest left."
  :why "how regular it is"
  :action '(go "timeline"))

(horizon-insight-define asked
  :when (and (> (plist-get f :asked) 0) 2)
  :label "Questions to the tutor"
  :value (plist-get f :asked)
  :note "in 7 days"
  :details "How often you asked about something: a step, a part of a figure, a tip, a number. Everything on a view can be asked about with a right click."
  :why "asking is part of learning")

(horizon-insight-define written-in
  :when (and (plist-get f :written) (>= (plist-get f :written-of) 3) 1)
  :label "A lesson is written in"
  :value (horizon-insight--span (plist-get f :written))
  :note (format "the middle of %d requests" (plist-get f :written-of))
  :details "How long the model takes to compose a lesson for you, from the request to the lesson, in the middle. What it took in all is in the usage view."
  :why "what the waits are"
  :action '(go "usage"))

;;;; What was shown, kept

(defun horizon-insight-file ()
  "The file every insight that was shown is written to, one in a line."
  (expand-file-name "insights/shown.eld" horizon-state-directory))

(defun horizon-insight-shown (&optional count)
  "The insights that were shown, the newest first; at most COUNT of them."
  (let ((file (horizon-insight-file)) entries)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((entry (ignore-errors
                         (car (read-from-string (buffer-substring (point) (line-end-position)))))))
            (when (and (consp entry) (keywordp (car entry))) (push entry entries)))
          (forward-line 1))))
    (if count (seq-take entries count) entries)))

(defun horizon-insight--words (insight)
  "INSIGHT in one line: its label, its value and its note."
  (format "%s: %s%s" (plist-get insight :label) (horizon-ui-number (plist-get insight :value))
          (if-let* ((note (plist-get insight :note))) (format " (%s)" note) "")))

;;;; Showing

(defun horizon-insight--menu (insight)
  "What the menu of INSIGHT offers."
  (let ((action (plist-get insight :action)))
    `(,@(when action
          `((,(car (horizon-tips--action-words action)) . (emit insight menu do))))
      ("Why this, why now" . (emit insight menu why))
      ("Ask about it…" . (emit insight menu ask))
      "--"
      ("Useful: more like it" . (emit insight menu useful))
      ("Not for me: fewer like it" . (emit insight menu not))
      ,@(when (plist-get insight :own)
          '(("Never this one" . (emit insight menu never))))
      "--"
      (,(if (plist-get insight :pinned) "Let others come again" "Keep it here") . (emit insight menu pin))
      (,(format "Another one (%d of the agent's wait)" (length horizon-insight--queue)) . (emit insight menu next))
      ("Copy it" . (emit insight menu copy))
      "--"
      ("Every insight that was shown, and all the numbers" . (emit insight menu timeline))
      ("Settings" . (emit insight menu settings))
      ("No insights any more" . (emit insight menu off)))))

(defun horizon-insight--note (insight)
  "What stands under the number of INSIGHT: its small line of bars and its note.
Nil where it has neither."
  (let ((note (string-join (delq nil (list (horizon-insight-spark (plist-get insight :spark))
                                           (plist-get insight :note)))
                           " ")))
    (and (not (string-empty-p note)) note)))

(defun horizon-insight--kind-words (kind)
  "What KIND of insight is called."
  (pcase kind ('forecast "Forecast") ('heuristic "Rule of thumb") (_ "Statistic")))

(defun horizon-insight-node ()
  "The part an insight stands in on the home view, or nil where none are wanted.
It is there also while no insight is, so that one can come without the view
being drawn anew."
  (when (horizon-insight-on-p)
    (let ((insight horizon-insight--current))
      ;; One of Horizon's own says how things stand now, not when it came.
      (when-let* (((plist-get insight :own))
                  (fresh (horizon-insight--own-make (plist-get insight :own-name))))
        (dolist (key '(:label :value :note :details :spark :figure :action))
          (setq insight (plist-put insight key (plist-get fresh key))))
        (setq horizon-insight--current insight))
      (if (null insight)
          `(:type stack :id ,horizon-insight--node-id :children nil)
        (let* ((note (horizon-insight--note insight))
               (details (string-join
                         (delq nil (list (plist-get insight :details)
                                         (and (plist-get insight :why)
                                              (format "Why now: %s." (string-remove-suffix "." (plist-get insight :why))))
                                         (if (plist-get insight :pinned) "It is kept here."
                                           (format "It stays %s." (horizon-insight--span (plist-get insight :seconds))))))
                         " ")))
          `(:type stack :id ,horizon-insight--node-id
            :children
            ((:type stat :id "horizon-insight-stat"
              ;; What kind of number it is stands with what it is.
              :props (:label ,(format "%s · %s" (plist-get insight :label)
                                      (downcase (horizon-insight--kind-words (plist-get insight :kind))))
                      :value ,(plist-get insight :value)
                      ,@(when note (list :note note))
                      :info ,details
                      :action (emit insight more) :does "shows what is behind it, in a window below"
                      :menu ,(horizon-insight--menu insight))))))))))

(defun horizon-insight--draw ()
  "Show the insight of the moment where the part for it is."
  (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              (index (buffer-local-value 'horizon-ui--index buffer))
              ((gethash horizon-insight--node-id index)))
    (with-current-buffer buffer
      (ignore-errors
        (horizon-ui-put-node horizon-insight--node-id
                             (or (horizon-insight-node)
                                 `(:type stack :id ,horizon-insight--node-id :children nil)))))))

(defun horizon-insight--in-sight-p ()
  "Non-nil if the home view itself is shown in a window."
  (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              ((get-buffer-window buffer 'visible))
              (index (buffer-local-value 'horizon-ui--index buffer)))
    (and (gethash horizon-insight--node-id index) t)))

(defun horizon-insight--hover-end ()
  "The mouse left the insight: add how long it was there."
  (when horizon-insight--hover
    (when horizon-insight--current
      (setq horizon-insight--current
            (plist-put horizon-insight--current :looked
                       (+ (or (plist-get horizon-insight--current :looked) 0)
                          (- (float-time) horizon-insight--hover)))))
    (setq horizon-insight--hover nil)))

(defun horizon-insight--over-place (place)
  "Note that the mouse came onto PLACE, or off all.
For `horizon-ui-over-functions'."
  (let ((on (and horizon-insight--current (stringp (plist-get place :node))
                 (string-prefix-p horizon-insight--node-id (plist-get place :node)))))
    (cond ((and on (not horizon-insight--hover)) (setq horizon-insight--hover (float-time)))
          ((not on) (horizon-insight--hover-end)))))

(defun horizon-insight--leave (&optional reaction)
  "Take the insight that is shown away and write it down, with REACTION if any."
  (when horizon-insight--timer (cancel-timer horizon-insight--timer) (setq horizon-insight--timer nil))
  (when-let* ((insight horizon-insight--current))
    (horizon-insight--hover-end)
    (setq insight horizon-insight--current)
    (let ((reaction (or reaction (plist-get insight :reaction)))
          (stayed (- (float-time) (or (plist-get insight :shown) (float-time)))))
      (setq horizon-insight--current nil)
      (horizon-tips--keep
       (list :time (plist-get insight :shown) :id (plist-get insight :id) :kind (plist-get insight :kind)
             :label (plist-get insight :label) :value (plist-get insight :value) :note (plist-get insight :note)
             :details (plist-get insight :details) :why (plist-get insight :why)
             :seconds (plist-get insight :seconds) :stayed stayed
             :looked (plist-get insight :looked) :opened (plist-get insight :opened)
             :reaction reaction :own-name (plist-get insight :own-name))
       (horizon-insight-file))
      (when (and reaction (not (plist-get insight :own)))
        (push (format "%s (\"%s\"): %s" (plist-get insight :id) (horizon-insight--words insight) reaction)
              horizon-insight--reactions)))))

(defun horizon-insight--next ()
  "Show the next insight, if there is one; non-nil if one is shown then.
The agent's come first, one of Horizon's own when none of them waits."
  (when-let* ((insight (or (pop horizon-insight--queue) (horizon-insight--own-next))))
    (when (plist-get insight :own-name)
      (setf (alist-get (plist-get insight :own-name) horizon-insight--last) (float-time)))
    (setq horizon-insight--current (append (list :shown (float-time)) insight))
    (setq horizon-insight--timer
          (run-at-time (plist-get insight :seconds) nil #'horizon-insight--over))
    t))

(defun horizon-insight--over ()
  "The time of the insight that is shown is over: the next one comes.
One the mouse is on stays, and so does one that is kept."
  (setq horizon-insight--timer nil)
  (cond ((plist-get horizon-insight--current :pinned))
        ((and horizon-insight--hover (< (- (float-time) horizon-insight--hover) 90))
         (setq horizon-insight--timer (run-at-time 4 nil #'horizon-insight--over)))
        (t (horizon-insight--leave)
           (horizon-insight-look))))

;;;###autoload
(defun horizon-insight-look ()
  "See to the insight: show one where the home view is in sight.
Called when a view is shown, when an insight's time is over and when the
agent queued one."
  (cond ((not (and (horizon-insight-on-p) (horizon-insight--in-sight-p)))
         ;; Out of sight: the one shown does not use up its time unseen.
         (when (and horizon-insight--current (not (plist-get horizon-insight--current :pinned)))
           (horizon-insight--leave)))
        (t
         (unless horizon-insight--current (horizon-insight--next))
         (unless (or horizon-insight--timer (null horizon-insight--current)
                     (plist-get horizon-insight--current :pinned))
           (setq horizon-insight--timer
                 (run-at-time (plist-get horizon-insight--current :seconds) nil #'horizon-insight--over)))
         (horizon-insight--draw)
         ;; Where tips are off, nobody else has the agent look.
         (unless (horizon-tips-on-p 'home) (horizon-tips--think 'home)))))

;;;; What the learner does with an insight

(defun horizon-insight--more (insight)
  "Show what is behind INSIGHT in a window below."
  (let* ((action (plist-get insight :action))
         (buffer
          (horizon-tips--popup
           (format "%s: %s" (horizon-insight--kind-words (plist-get insight :kind)) (plist-get insight :label))
           `((:type stat :props (:label ,(plist-get insight :label) :value ,(plist-get insight :value)
                                 ,@(when-let* ((note (horizon-insight--note insight))) (list :note note))))
             ,@(when (plist-get insight :details) `((:type text :props (:text ,(plist-get insight :details)))))
             ,@(when (plist-get insight :figure) (list (plist-get insight :figure)))
             ,@(when (plist-get insight :why)
                 `((:type text :props (:tone dim :text ,(format "Why now: %s." (string-remove-suffix "." (plist-get insight :why)))))))
             (:type text
              :props (:tone dim
                      :text ,(if (plist-get insight :own)
                                 "Horizon reckoned it from your log and what is due; nothing was asked of the model for it."
                               "The agent that makes the tips found it in your numbers, which it reads and reckons with its tools.")))
             (:type row :children
              (,@(when action
                   (pcase-let ((`(,label ,does) (horizon-tips--action-words action)))
                     `((:type button :props (:label ,label :action (emit insight do) :does ,does)))))
               (:type button :props (:label "Ask" :tone plain :action (emit insight ask)
                                     :info "Asks the tutor about this number; it is told what it says and what is behind it"))
               (:type button :props (:label "Useful" :tone plain :action (emit insight useful)
                                     :info "More like it"))
               (:type button :props (:label "Not for me" :tone plain :action (emit insight not)
                                     :info "Fewer like it; another one comes"))
               (:type button :props (:label "All the numbers" :tone plain :action (emit insight timeline)
                                     :info "Every insight that was shown, and the numbers they come from"))))))))
    (with-current-buffer buffer
      (setq horizon-ui-host
            (plist-put (copy-sequence horizon-ui-host) :emit
                       (lambda (&rest arguments)
                         (when (eq (car arguments) 'insight)
                           (apply #'horizon-insight-emit (cdr arguments)))))))
    ;; From its beginning, and as high as six lines in ten if it needs them.
    (when-let* ((window (get-buffer-window buffer)))
      (fit-window-to-buffer window (max 8 (round (* 0.6 (frame-height (window-frame window))))))
      (with-selected-window window
        (goto-char (point-min))
        (set-window-start window (point-min))))
    buffer))

(defun horizon-insight--do (insight)
  "Do what INSIGHT offers, asking first where it must."
  (when-let* ((action (plist-get insight :action)))
    (pcase-let* ((`(,_label ,does) (horizon-tips--action-words action))
                 (kind (plist-get action :kind))
                 (target (plist-get action :target))
                 (yes (or (not (horizon-tips--asks-p action))
                          (funcall horizon-tips-confirm-function
                                   (format "This %s. Do it? " (string-remove-suffix "; asks first" does))))))
      (cond
       ((not yes) (message "Horizon: left as it is"))
       ((eq kind 'explain) (horizon-tips--popup "More about it" `((:type text :props (:text ,target)))))
       ((memq kind '(go command))
        (plist-put insight :reaction (if (eq kind 'go) "went there" "tried it"))
        (let ((command (horizon-tips--action-command action)))
          (when (eq kind 'go) (horizon-tips--view-there command))
          (call-interactively command)))
       ((eq kind 'set)
        (customize-set-variable (car target) (cdr target))
        (message "Horizon: %s is now %s for this session" (car target) (horizon-tips--short (cdr target) 40)))
       ((eq kind 'lisp)
        (condition-case err
            (message "Horizon: it gave %s" (horizon-tips--short (eval target t)))
          (error (message "Horizon: that did not work: %s" (error-message-string err)))))))))

(defun horizon-insight-ask (insight)
  "Ask the tutor about INSIGHT: what can be asked is offered, the insight is told."
  (require 'horizon-ask)
  (plist-put insight :reaction "asked about it")
  (horizon-ask
   (list :node "horizon-insight-stat" :title "This number"
         :info (horizon-insight--words insight)
         :text (string-join
                (delq nil
                      (list (format "A number Horizon shows the learner on the home view, beside their level, as a %s about their own learning: %s"
                                    (downcase (horizon-insight--kind-words (plist-get insight :kind)))
                                    (horizon-insight--words insight))
                            (when-let* ((details (plist-get insight :details))) (format "What is behind it: %s" details))
                            (when-let* ((why (plist-get insight :why))) (format "Why it is shown now: %s" why))
                            (concat "The numbers it comes from:\n" (horizon-insight-numbers-words))))
                "\n"))))

(defun horizon-insight-emit (what &optional by)
  "Do WHAT the learner asked of the insight that is shown.
`more', `do', `ask', `why', `useful', `not', `never', `pin', `next', `copy',
`timeline', `settings', `off', `strata'.  `menu' before one of them says
that it came from the menu."
  (if (eq what 'menu) (horizon-insight-emit by)
    (let ((insight horizon-insight--current))
      (pcase what
        ('timeline (horizon-insights))
        ('strata (horizon-insight-strata))
        ('settings (require 'horizon-views) (horizon-settings))
        ('off (horizon-set-pref :insights 'off) (horizon-save)
              (horizon-insight--leave "switched insights off")
              (horizon-insight--draw)
              (message "Horizon: no insights any more; the settings bring them back"))
        ((guard (null insight)) (message "Horizon: no insight is shown now"))
        ('more (plist-put insight :opened t) (horizon-insight--more insight))
        ('do (horizon-insight--do insight))
        ('ask (horizon-insight-ask insight))
        ('why (message "Horizon: %s" (or (plist-get insight :why) "nothing was said about why")))
        ('copy (kill-new (horizon-insight--words insight)) (message "Horizon: copied: %s" (current-kill 0)))
        ('pin (setq horizon-insight--current
                    (plist-put insight :pinned (not (plist-get insight :pinned))))
              (when (and (plist-get insight :pinned) horizon-insight--timer)
                (cancel-timer horizon-insight--timer) (setq horizon-insight--timer nil))
              (horizon-insight-look)
              (message (if (plist-get horizon-insight--current :pinned)
                           "Horizon: it is kept here until you let others come again"
                         "Horizon: others come again")))
        (_ (when (and (eq what 'never) (plist-get insight :own-name))
             (horizon-set-pref :insights-never
                               (cl-adjoin (plist-get insight :own-name) (horizon-pref :insights-never)))
             (horizon-save))
           ;; The window about it has nothing to be about any more.
           (when-let* ((window (get-buffer-window "*horizon-tip*"))) (quit-window nil window))
           (horizon-insight--leave (pcase what
                                     ('useful "useful") ('not "not for me")
                                     ('never "never this one") (_ "asked for another")))
           (horizon-insight-look)
           (pcase what
             ('useful (message "Horizon: noted, more like it"))
             ('not (message "Horizon: noted, fewer like it"))
             ('never (message "Horizon: noted, not this one any more"))))))))

;;;; The agent

(defconst horizon-insight-system
  "

# Insights

Beside the tips you keep a second, smaller queue: insights. On the home view, right of the learner's level, stands one number with a few words: a statistic (what was), a rule of thumb (what the numbers suggest) or a forecast (what is to be expected), about this learner's own learning. Horizon has some of its own (insights_shown marks them); yours go before them, and should say what a fixed program cannot: a connection between two numbers, a trend, something that changed, a forecast for what the learner is working on right now, what a number means for the next lesson.

Look before you write:
- horizon_numbers: every number Horizon has about this learner's learning: points, level and pace, the last weeks day by day, first tries right by hour, by concept and by kind of exercise, what is due day by day, the chance to recall, the courses and how far they are.
- horizon_log: the events themselves (answer, lesson, review, request, composed, asked, peek), for what the summary does not say.
- reckon: a calculator. Every number you show that you did not read is reckoned with it, never in your head: a rate, a difference, a date.
- insights_shown: the insights shown before, and what the learner did with each (useful, not for me, opened, asked about it, how long they looked).

For each insight you give:
- kind: statistic, heuristic or forecast.
- label: what the number is, at most 30 characters, no full stop.
- value: the number or at most three words, shown large: \"84 %\", \"in 6 days\", \"9 o'clock\". At most 18 characters.
- note: a few words under it that make it mean something: against what, since when. At most 40 characters.
- details: two to four sentences, shown under the mouse and in the window a click opens: how it was reckoned, from how many answers, and what follows from it. Be honest about small numbers: say when it is a hint and not a finding.
- why: why this one, now.
- seconds: how long it stays, 20 to 600; about 90.
- spark: optional, numbers with commas between (at most 30), drawn as a small line of bars before the note: the series the number comes from.
- figure: optional, one part of the library as JSON, shown in the window: a chart ({\"type\": \"chart\", \"title\": …, \"kind\": \"bar\" or \"line\", \"labels\": [ … ], \"series\": [{\"name\": …, \"values\": [ … ]}]}), a table, a heat, a progress. Its numbers are read or reckoned, like every other.
- action and target: optional, what can be done about it, as for a tip (go, command, explain, set, lisp).

Never the same insight in other words, never one without a number of this learner behind it, no praise and no blame. Where there is too little to say anything sound (a handful of answers), say that as it is or queue nothing. Keep two to four insights waiting: insight_add, insight_drop, insights_queue."
  "What the agent that makes the tips is told about the insights, after the rest.")

(defun horizon-insight--queue-words ()
  "The insight shown and those of the agent that wait, as text."
  (concat
   (if-let* ((insight horizon-insight--current))
       (format "Shown now: %s%s\n" (horizon-insight--words insight)
               (if (plist-get insight :own) " (Horizon's own)" (format " [%s]" (plist-get insight :id))))
     "None is shown now.\n")
   (if horizon-insight--queue
       (mapconcat (lambda (insight) (format "%s: %s" (plist-get insight :id) (horizon-insight--words insight)))
                  horizon-insight--queue "\n")
     "None of yours waits.")))

(defun horizon-insight--prompt-words ()
  "What the agent is told about the insights at the beginning of a turn, or nil."
  (when (horizon-insight-on-p)
    (concat "# The insights\n" (horizon-insight--queue-words)
            (when horizon-insight--reactions
              (prog1 (concat "\nWhat the learner did with yours since your last turn:\n"
                             (string-join (reverse horizon-insight--reactions) "\n"))
                (setq horizon-insight--reactions nil))))))

(defun horizon-insight-wanting ()
  "Words for the agent if it should make insights now, or nil."
  (when (and (horizon-insight-on-p) (horizon-insight--in-sight-p)
             (< (length horizon-insight--queue) horizon-insight-enough)
             ;; With nothing counted there is nothing to find.
             (> (plist-get (horizon-insight-facts) :answers-all) 0))
    (format "%s Read horizon_numbers, then queue the next insights."
            (if horizon-insight--queue "Only one insight of yours waits." "No insight of yours waits."))))

(defun horizon-insight--made (kind label value note why details seconds spark figure action target)
  "An insight of what the agent gave, as (INSIGHT) or (nil . WHAT-IS-WRONG)."
  (cl-flet ((text (value) (and value (not (equal value "")) (string-trim (format "%s" value)))))
    (let* ((kind (and (text kind) (intern (downcase (text kind)))))
           (label (text label)) (value (text value)) (note (text note))
           (action (horizon-tips--action action target))
           (spark (and (text spark)
                       (mapcar #'string-to-number (split-string (text spark) "[, \n]+" t))))
           (figure (when (text figure)
                     (condition-case err
                         (let* ((tree (horizon-ui-read-json (text figure)))
                                ;; Properties in an object of their own are meant the same.
                                (inner (plist-get (plist-get tree :props) :props))
                                (tree (if (consp inner) (plist-put (copy-sequence tree) :props inner) tree)))
                           (pcase (horizon-ui-check tree)
                             (`(,node . ,problems)
                              (if (and node (null problems)) (list node)
                                (cons nil (format "The figure: %s" (string-join (mapcar (lambda (problem) (format "%s" (cdr problem))) problems) " ")))))
                             (_ (cons nil "The figure is no part of the library."))))
                       (error (cons nil (format "The figure is not JSON of a part: %s" (error-message-string err)))))))
           (same (and label
                      (cl-find-if (lambda (other) (equal (downcase (plist-get other :label)) (downcase label)))
                                  (append (and horizon-insight--current (list horizon-insight--current))
                                          horizon-insight--queue)))))
      (cond ((not (memq kind '(statistic heuristic forecast)))
             (cons nil "`kind' is statistic, heuristic or forecast."))
            ((or (null label) (null value)) (cons nil "An insight needs its label and its value."))
            ((> (length label) 30) (cons nil "The label is longer than 30 characters."))
            ((> (length value) 18) (cons nil "The value is longer than 18 characters: the number or at most three words."))
            ((and note (> (length note) 40)) (cons nil "The note is longer than 40 characters."))
            ((not (string-match-p "[0-9]" (concat value " " (or note "") " " (or (text details) ""))))
             (cons nil "No number is in it. An insight is a number of this learner with what it means."))
            ((and (text details) (> (length (text details)) 700)) (cons nil "The details are longer than 700 characters."))
            (same (cons nil (format "One with that label is there already: %s. Say something else, or drop it first."
                                    (horizon-insight--words same))))
            ((and spark (or (> (length spark) 30) (not (cdr spark))))
             (cons nil "`spark' is 2 to 30 numbers, commas between."))
            ((cdr figure) figure)
            ((cdr action) action)
            (t (list (list :id (format "i%d" (cl-incf horizon-insight--count))
                           :kind kind :label label :value value :note note
                           :why (text why) :details (text details)
                           :seconds (max 20 (min 600 (if (numberp seconds) seconds 90)))
                           :spark spark :figure (car figure) :action (car action)
                           :made (float-time))))))))

(defun horizon-insight-tool-add (kind label value note why &optional details seconds spark figure action target place)
  "Put an insight into the queue; what the agent is told of it.
KIND LABEL VALUE NOTE WHY DETAILS SECONDS SPARK FIGURE ACTION TARGET are
as `horizon-insight-system' says; PLACE is where in the queue, 1 the next."
  (pcase (horizon-insight--made kind label value note why details seconds spark figure action target)
    (`(nil . ,wrong) (format "Not taken: %s" wrong))
    (`(,insight)
     (let ((at (if (and (integerp place) (>= place 1)) (min (1- place) (length horizon-insight--queue))
                 (length horizon-insight--queue))))
       (setq horizon-insight--queue
             (append (seq-take horizon-insight--queue at) (list insight) (seq-drop horizon-insight--queue at)))
       (run-at-time 0 nil #'horizon-insight-look)
       (format "Taken as %s. %d wait." (plist-get insight :id) (length horizon-insight--queue))))))

(defun horizon-insight-tool-drop (id)
  "Take the waiting insight ID out of the queue; what the agent is told."
  (if-let* ((insight (cl-find id horizon-insight--queue
                              :key (lambda (insight) (plist-get insight :id)) :test #'equal)))
      (progn (setq horizon-insight--queue (delq insight horizon-insight--queue))
             (format "Dropped. %d wait." (length horizon-insight--queue)))
    (format "No waiting insight is called %s." id)))

(defun horizon-insight-tool-queue () "What the agent is told of the queue." (horizon-insight--queue-words))

(defun horizon-insight-tool-numbers () "What the agent is told of the numbers." (horizon-insight-numbers-words))

(defun horizon-insight-tool-shown (&optional count)
  "What the agent is told of the last COUNT (30) insights that were shown."
  (let ((shown (horizon-insight-shown (if (integerp count) (max 1 (min 100 count)) 30))))
    (if (null shown) "None was shown yet."
      (mapconcat
       (lambda (entry)
         (format "%s %s%s: %s; stayed %s%s%s%s"
                 (format-time-string "%F %H:%M" (plist-get entry :time))
                 (plist-get entry :kind)
                 (if (plist-get entry :own-name) " (Horizon's own)" "")
                 (horizon-insight--words entry)
                 (horizon-insight--span (or (plist-get entry :stayed) 0))
                 (if (> (or (plist-get entry :looked) 0) 1)
                     (format ", the mouse on it %d s" (round (plist-get entry :looked))) "")
                 (if (plist-get entry :opened) ", opened" "")
                 (if (plist-get entry :reaction) (format ", %s" (plist-get entry :reaction)) "")))
       shown "\n"))))

(defun horizon-insight-tool-log (&optional kind days)
  "What the agent is told of the log: events of KIND in the last DAYS (14).
Texts and what was sent to the model are left out."
  (let* ((kind (and kind (not (equal kind "")) (intern (downcase (string-trim (format "%s" kind))))))
         (days (if (integerp days) (max 1 (min 90 days)) 14))
         (since (- (float-time) (* 86400 days)))
         (events (seq-filter (lambda (event)
                               (and (numberp (plist-get event :time)) (> (plist-get event :time) since)
                                    (or (null kind) (eq (plist-get event :what) kind))))
                             (horizon-log-events)))
         (print-length 8) (print-level 3))
    (if (null events)
        (format "Nothing%s in the last %d days." (if kind (format " of the kind %s" kind) "") days)
      (concat
       (format "%d events, the newest last%s:\n" (length events)
               (if (> (length events) 250) "; the last 250 are shown" ""))
       (mapconcat
        (lambda (event)
          (concat (format-time-string "%F %H:%M" (plist-get event :time))
                  (cl-loop for (key value) on event by #'cddr
                           unless (memq key '(:time :texts :why :text :prompt))
                           concat (format " %s %s" key
                                          (truncate-string-to-width (prin1-to-string value) 60 nil nil "…")))))
        (last events 250) "\n")))))

(defun horizon-insight-tool-reckon (expression)
  "What EXPRESSION comes to, by Emacs' calculator; what the agent is told."
  (require 'calc)
  (let ((result (ignore-errors (calc-eval (format "%s" expression)))))
    (cond ((stringp result) result)
          ((consp result) (format "Not reckoned: %s" (cadr result)))
          (t "Not reckoned: write it as the calculator takes it, as in: round(100 * 17 / 23)"))))

(defun horizon-insight-tools ()
  "The tools of the agent for the insights, as gptel has them."
  (when (fboundp 'gptel-make-tool)
    (list
     (gptel-make-tool :name "horizon_numbers" :category "horizon" :function #'horizon-insight-tool-numbers
                      :description "Every number Horizon has about this learner's learning, as text" :args nil)
     (gptel-make-tool :name "horizon_log" :category "horizon" :function #'horizon-insight-tool-log
                      :description "The events of the learner's log, one in a line"
                      :args '((:name "kind" :type string :description "answer, lesson, review, request, composed, asked or peek; all without" :optional t)
                              (:name "days" :type integer :description "How many days back (14)" :optional t)))
     (gptel-make-tool :name "reckon" :category "horizon" :function #'horizon-insight-tool-reckon
                      :description "A calculator: what an expression comes to, as in round(100 * 17 / 23)"
                      :args '((:name "expression" :type string :description "The expression")))
     (gptel-make-tool :name "insights_shown" :category "horizon" :function #'horizon-insight-tool-shown
                      :description "The insights shown before, and what the learner did with each"
                      :args '((:name "count" :type integer :description "How many, newest first (30)" :optional t)))
     (gptel-make-tool :name "insights_queue" :category "horizon" :function #'horizon-insight-tool-queue
                      :description "The insight shown now and those of yours that wait, with their names" :args nil)
     (gptel-make-tool :name "insight_add" :category "horizon" :function #'horizon-insight-tool-add
                      :description "Put an insight into the queue: at its end, or at `place` (1 is the next)"
                      :args '((:name "kind" :type string :description "statistic, heuristic or forecast")
                              (:name "label" :type string :description "What the number is, at most 30 characters")
                              (:name "value" :type string :description "The number or at most three words, at most 18 characters")
                              (:name "note" :type string :description "A few words under it, at most 40 characters")
                              (:name "why" :type string :description "Why this one, now")
                              (:name "details" :type string :description "Two to four sentences: how it was reckoned, what follows" :optional t)
                              (:name "seconds" :type integer :description "How long it stays, 20 to 600" :optional t)
                              (:name "spark" :type string :description "Numbers with commas between, for a small line of bars" :optional t)
                              (:name "figure" :type string :description "One part of the library as JSON, shown in the window" :optional t)
                              (:name "action" :type string :description "What can be done about it: explain, go, command, set or lisp" :optional t)
                              (:name "target" :type string :description "What the action takes" :optional t)
                              (:name "place" :type integer :description "Where in the queue, 1 the next" :optional t)))
     (gptel-make-tool :name "insight_drop" :category "horizon" :function #'horizon-insight-tool-drop
                      :description "Take a waiting insight out of the queue"
                      :args '((:name "id" :type string :description "Its name, like i3"))))))

;;;; Every insight that was shown, and the numbers

(defun horizon-insight--folded (text width)
  "TEXT with every line longer than WIDTH broken at blanks, what follows indented."
  (mapconcat
   (lambda (line)
     (let (out)
       (while (> (string-width line) width)
         ;; A blank in the indentation is no place to break: the line would
         ;; never get shorter.
         (let* ((blank (cl-position ?\s line :end width :from-end t))
                (at (if (and blank (> blank 4)) blank width)))
           (push (substring line 0 at) out)
           (setq line (concat "    " (string-trim-left (substring line at))))))
       (string-join (nreverse (cons line out)) "\n")))
   (split-string text "\n") "\n"))

;;;###autoload
(defun horizon-insights ()
  "Show the insights: the one of the moment, what waits, what was shown.
Also every number they come from."
  (interactive)
  (require 'horizon-views)
  (let* ((shown (horizon-insight-shown))
         (count (lambda (reaction)
                  (cl-count reaction shown :key (lambda (entry) (plist-get entry :reaction)) :test #'equal)))
         (now (or horizon-insight--current (horizon-insight--own-next)))
         (fitting (let ((f (horizon-insight-facts)))
                    (delq nil (mapcar (lambda (own) (horizon-insight--own-make (car own) f)) horizon-insight-own)))))
    (horizon-views--show
     "Insights: what your numbers say" #'horizon-insights
     `((:type text
        :props (:tone dim
                :text "On the home view, beside the level, stands one number at a time: a statistic, a rule of thumb or a forecast about your own learning. Horizon reckons some itself; the agent that makes the tips finds others in the same numbers, with a calculator. Here is everything they come from."))
       (:type row :children
        ((:type stat :props (:label "Shown" :value ,(length shown)))
         (:type stat :props (:label "Opened" :value ,(cl-count-if (lambda (entry) (plist-get entry :opened)) shown)))
         (:type stat :props (:label "Useful" :value ,(funcall count "useful")))
         (:type stat :props (:label "Not for me" :value ,(funcall count "not for me")))))
       ,@(when now
           `((:type heading :props (:level 2 :text ,(if horizon-insight--current "Shown now" "The next one")))
             (:type stat :props (:label ,(format "%s · %s" (plist-get now :label)
                                                 (downcase (horizon-insight--kind-words (plist-get now :kind))))
                                 :value ,(plist-get now :value)
                                 ,@(when-let* ((note (horizon-insight--note now))) (list :note note))))
             ,@(when (plist-get now :details) `((:type text :props (:text ,(plist-get now :details)))))
             ,@(when (plist-get now :figure) (list (plist-get now :figure)))))
       (:type fold :props (:label ,(format "What can be said now: %d of Horizon's own %d" (length fitting)
                                           (length horizon-insight-own))
                           :value t)
        :children
        ((:type table
          :props (:columns ("Kind" "What" "Number" "With it")
                  :rows ,(mapcar (lambda (insight)
                                   (list (horizon-insight--kind-words (plist-get insight :kind))
                                         (plist-get insight :label)
                                         (horizon-ui-number (plist-get insight :value))
                                         (or (plist-get insight :note) "")))
                                 fitting)))))
       ,@(when horizon-insight--queue
           `((:type fold :props (:label ,(format "The agent's that wait: %d" (length horizon-insight--queue)) :value t)
              :children
              ((:type text :props (:text ,(mapconcat (lambda (insight) (concat "- " (horizon-insight--words insight)))
                                                     horizon-insight--queue "\n")))))))
       ,@(when shown
           `((:type fold :props (:label ,(format "Shown before: %d" (length shown)))
              :children
              ((:type table
                :props (:columns ("When" "What" "Stayed" "You")
                        :rows ,(mapcar
                                (lambda (entry)
                                  (list (format-time-string "%F %H:%M" (plist-get entry :time))
                                        (concat (horizon-insight--words entry)
                                                (if (plist-get entry :own-name) "" " (the agent's)"))
                                        (horizon-insight--span (or (plist-get entry :stayed) 0))
                                        (string-join
                                         (delq nil (list (plist-get entry :reaction)
                                                         (and (plist-get entry :opened) "opened")
                                                         (and (> (or (plist-get entry :looked) 0) 1)
                                                              (format "looked %d s" (round (plist-get entry :looked))))))
                                         ", ")))
                                (seq-take shown 80))))))))
       (:type fold :props (:label "All the numbers")
        :children ((:type code :props (:text ,(horizon-insight--folded (horizon-insight-numbers-words) 84)))))
       (:type row :children
        (,@(when (and (fboundp 'strata-timeline) (file-exists-p (horizon-insight-file)))
             '((:type button :props (:label "In strata's timeline" :action (emit insight strata)
                                     :info "The file the insights are written to, every state it was in"))))
         (:type button :props (:label "Points and level" :action (emit points)))
         (:type button :props (:label "Analytics" :action (emit analytics)))
         (:type button :props (:label "Settings" :action (emit settings)))))))))

(defun horizon-insight-strata ()
  "Open the file of the insights in strata's timeline."
  (interactive)
  (if (and (fboundp 'strata-timeline) (file-exists-p (horizon-insight-file)))
      (with-current-buffer (find-file-noselect (horizon-insight-file))
        (pop-to-buffer (current-buffer))
        (call-interactively #'strata-timeline))
    (user-error "strata is not there, or no insight was shown yet")))

(add-hook 'horizon-ui-over-functions #'horizon-insight--over-place)

(provide 'horizon-insight)
;;; horizon-insight.el ends here
