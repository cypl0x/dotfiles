;;; horizon-tips-own.el --- Tips with a logic of their own  -*- lexical-binding: t; -*-

;;; Commentary:

;; The tips that come with Horizon.  Each is a small program: Lisp says
;; when it fits (and how much it matters then), what it says (worked out
;; from how things stand: a title, a number, the key a command has here),
;; how long it stays, and what a click on it does.  They need no model, so
;; there is always something worth saying, also offline and before the
;; agent's first tips are there.
;;
;;   (horizon-tips-define review-due
;;     :when (let ((due (horizon-tips-due))) (and (> due 0) (+ 5 (min due 20))))
;;     :text (format "%d due for review." (horizon-tips-due))
;;     :action '(command horizon-review))
;;
;; `:when' is evaluated when a tip is wanted.  nil: not now.  A number is
;; how much it matters now, the highest first; anything else counts as 1.
;; The other forms see what `:when' gave as `it'.  A tip is not shown again
;; before `:again' days are over (14), and never again once the learner
;; said so.  Your own are defined the same way, in your configuration.
;;
;; The agent's tips come first; one of these is shown when none of the
;; agent's waits, and before them when it is pressing (8 or more).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)
(require 'horizon-course)
(require 'horizon-tips)

(declare-function horizon-tutors "horizon-tutor")
(declare-function horizon-notebook-notes "horizon-notebook")
(declare-function horizon-shelves-list "horizon-shelf")
(defvar horizon--questions)
(defvar horizon-material-directory)
(defvar horizon-gamification)
(defvar horizon-hint-delays)
(defvar horizon-fsrs-retention)
(defvar strata-record-mode)

(defvar horizon-tips-own nil
  "The tips that come with Horizon and your own: (NAME . PLIST), in order.
Made by `horizon-tips-define'.")

(defconst horizon-tips-own-pressing 8
  "What `:when' gives at least for a tip that goes before the agent's.")

(defmacro horizon-tips-define (name &rest plist)
  "Define the tip NAME, a symbol, by the forms of PLIST.
:when     when it fits: nil, a number (how much it matters), or non-nil.
          Without it the tip always fits.
:text     the tip, a string of one idea, at most 280 characters.
:details  more for the hover, a string or nil.
:why      why now, in a few words, for the timeline.
:seconds  how long it stays; without it, by the length of the text.
:action   what a click does, a list (KIND TARGET): (explain TEXT),
          (go VIEW), (command COMMAND), (set (OPTION . VALUE)), (lisp FORM).
:icon     the name of an icon of the library (a string, not a form).
:where    `home', `wait', the name of an overview (as `horizon-tips--views'
          has it: `progress', `usage', `settings') or `any' (not a form).
:again    days before it is shown again (14; not a form).
All but the last three are forms, evaluated each time; those after :when
see what it gave as `it'."
  (declare (indent 1))
  (cl-flet ((form (key) `(lambda (it) (ignore it) ,(plist-get plist key))))
    `(horizon-tips-own-put
      ',name
      (list :when (lambda () ,(if (plist-member plist :when) (plist-get plist :when) t))
            :text ,(form :text) :details ,(form :details) :why ,(form :why)
            :seconds ,(form :seconds) :action ,(form :action)
            :icon ,(plist-get plist :icon)
            :where ',(or (plist-get plist :where) 'any)
            :again ,(or (plist-get plist :again) 14)))))

(defun horizon-tips-own-put (name tip)
  "Let NAME be the tip TIP, in the place it had if there was one of that name."
  (if-let* ((cell (assq name horizon-tips-own)))
      (setcdr cell tip)
    (setq horizon-tips-own (append horizon-tips-own (list (cons name tip)))))
  name)

;;;; How things stand, for the forms of a tip

(defvar horizon-tips-own--facts nil
  "While tips are looked through: what was found out already, a hash table.")

(defmacro horizon-tips-own--fact (key &rest body)
  "What BODY gives, worked out once a round and kept as KEY."
  (declare (indent 1))
  `(horizon-tips-own--cached ',key (lambda () ,@body)))

(defun horizon-tips-own--cached (key make)
  "The value kept as KEY; MAKE works it out the first time in a round."
  (if (null horizon-tips-own--facts) (funcall make)
    (let ((value (gethash key horizon-tips-own--facts 'none)))
      (if (eq value 'none) (puthash key (funcall make) horizon-tips-own--facts) value))))

(defun horizon-tips-courses ()
  "The learner's courses, each a plist :course :title :done :all :ready.
:done and :all count lessons, :ready those that are composed."
  (horizon-tips-own--fact courses
    (mapcar (lambda (course)
              (let ((lessons (horizon-course-lessons course)))
                (list :course course :title (plist-get course :title)
                      :done (cl-count-if (lambda (lesson) (horizon-lesson-done-p course lesson)) lessons)
                      :all (length lessons)
                      :ready (cl-count-if #'horizon-lesson-ready-p lessons))))
            (ignore-errors (horizon-courses)))))

(defun horizon-tips-course (predicate)
  "The first course of `horizon-tips-courses' PREDICATE holds for, or nil.
PREDICATE is called with the lessons done, all of them, and those ready."
  (cl-find-if (lambda (course)
                (funcall predicate (plist-get course :done) (plist-get course :all) (plist-get course :ready)))
              (horizon-tips-courses)))

(defun horizon-tips-lessons-done ()
  "How many lessons the learner finished, over all courses."
  (apply #'+ (mapcar (lambda (course) (plist-get course :done)) (horizon-tips-courses))))

(defun horizon-tips-due ()
  "How many things are due for review."
  (horizon-tips-own--fact due (length (ignore-errors (horizon-memories-due)))))

(defun horizon-tips-memories ()
  "How many things are remembered for review at all."
  (horizon-tips-own--fact memories
    (let ((memories (plist-get (horizon-state) :memories)))
      (if (hash-table-p memories) (hash-table-count memories) 0))))

(defun horizon-tips-used (command)
  "How often COMMAND of Horizon was used since tips exist."
  (gethash command (horizon-tips--used) 0))

(defun horizon-tips-unused-p (&rest commands)
  "Non-nil if none of COMMANDS was used since tips exist."
  (cl-every (lambda (command) (zerop (horizon-tips-used command))) commands))

(defun horizon-tips-key (command)
  "How COMMAND is reached here, marked for a text: its keys, or M-x and its name."
  (if-let* ((keys (horizon-tips--key command)))
      (format "<kbd>%s</kbd>" keys)
    (format "`M-x %s`" command)))

(defun horizon-tips-count (n one many)
  "N with ONE or MANY after it, as in \"3 lessons are\"."
  (format "%d %s" n (if (= n 1) one many)))

(defun horizon-tips-log (what)
  "How many events of the kind WHAT (`answer', `request') the log has."
  (cl-count what (horizon-tips-own--fact log (ignore-errors (horizon-log-events)))
            :key (lambda (event) (plist-get event :what))))

(defun horizon-tips-days ()
  "On how many days something was answered or read."
  (horizon-tips-own--fact days (length (ignore-errors (horizon-active-days)))))

(defun horizon-tips-xp ()
  "The learner's points."
  (or (plist-get (horizon-state) :xp) 0))

(defun horizon-tips-notes ()
  "How many notes Horizon holds about the learner."
  (horizon-tips-own--fact notes
    (length (and (fboundp 'horizon-notebook-notes) (ignore-errors (horizon-notebook-notes))))))

(defun horizon-tips-materials ()
  "How many things written to read lie ready."
  (horizon-tips-own--fact materials
    (let ((directory (bound-and-true-p horizon-material-directory)))
      (if (and directory (file-directory-p directory))
          (length (directory-files directory nil "\\.\\(org\\|pdf\\)\\'"))
        0))))

(defun horizon-tips-hour ()
  "The hour of the day, 0 to 23."
  (string-to-number (format-time-string "%H")))

;;;; Which one, now

(defun horizon-tips-own--last ()
  "When each tip of these was last shown: an alist of name to time."
  (horizon-tips-own--fact last
    (let (last)
      (dolist (entry (horizon-tips-shown 400))
        (when-let* ((name (plist-get entry :own-name)))
          (unless (assq name last) (push (cons name (plist-get entry :time)) last))))
      last)))

(defun horizon-tips-own--make (name tip it where &optional again)
  "The tip NAME as it is shown, of its definition TIP; nil if it has no words.
IT is what its `:when' gave, WHERE where it is shown.  One whose words
were shown not long ago is none, unless AGAIN."
  (cl-flet ((value (key) (condition-case nil (funcall (plist-get tip key) it) (error nil))))
    (let* ((text (value :text))
           (action (pcase (value :action)
                     (`(,kind ,target) (car (horizon-tips--action kind target))))))
      (when (and (stringp text) (not (string-blank-p text)) (<= (length (horizon-ui-markup text)) 280)
                 (or again (not (horizon-tips--like-before text))))
        (let ((seconds (value :seconds)) (details (value :details)) (why (value :why)))
          (list :id (format "t%d" (cl-incf horizon-tips--count))
                :text text
                :seconds (if (numberp seconds) (max 6 (min 120 seconds))
                           ;; To read it twice and decide.
                           (max 12 (min 90 (round (+ 8 (/ (length text) 3.0))))))
                :why (if (and (stringp why) (not (string-blank-p why))) why
                       "it fits how things stand now")
                :details (and (stringp details) (not (string-blank-p details)) details)
                :icon (and (plist-get tip :icon)
                           (member (plist-get tip :icon) (ignore-errors (horizon-icon-names)))
                           (list :name (plist-get tip :icon)))
                :where where :action action
                :command (horizon-tips--action-command action)
                :made (float-time) :own t :own-name name))))))

(defun horizon-tips-own-candidates (where &optional again)
  "The tips that fit now, the learner being WHERE: (WEIGHT NAME TIP IT) each.
The one that matters most first; among equals the one not shown longest.
With AGAIN also those shown not long ago, and the one not shown longest
first whatever it weighs."
  (let* ((never (horizon-pref :tips-never))
         (last (horizon-tips-own--last))
         (now (float-time)) fitting)
    (dolist (entry horizon-tips-own)
      (pcase-let* ((`(,name . ,tip) entry)
                   (shown (alist-get name last)))
        (when (and (not (memq name never))
                   (memq (plist-get tip :where) (list 'any where))
                   (or again (null shown) (> (- now shown) (* 86400 (plist-get tip :again)))))
          (when-let* ((it (condition-case nil (funcall (plist-get tip :when)) (error nil))))
            (push (list (if (numberp it) it 1) name tip it (or shown 0)) fitting)))))
    (sort (nreverse fitting)
          (lambda (a b) (if again (< (nth 4 a) (nth 4 b))
                          (or (> (car a) (car b))
                              (and (= (car a) (car b)) (< (nth 4 a) (nth 4 b)))))))))

(defun horizon-tips-own-next (where &optional pressing again)
  "The tip of these that fits best now, the learner being WHERE; nil if none.
With PRESSING, only one that matters `horizon-tips-own-pressing' or more.
With AGAIN, also one that was shown not long ago."
  (let ((horizon-tips-own--facts (make-hash-table :test #'eq)))
    (cl-some (lambda (candidate)
               (pcase-let ((`(,weight ,name ,tip ,it) candidate))
                 (and (or (not pressing) (>= weight horizon-tips-own-pressing))
                      (horizon-tips-own--make name tip it where again))))
             (horizon-tips-own-candidates where again))))

;;;; Beginning

(horizon-tips-define first-course
  :when (and (null (horizon-tips-courses)) (not (bound-and-true-p horizon--questions)) 9)
  :where home :icon "rocket" :again 2
  :text "There is no course yet. <kbd>o</kbd> on the home view asks what you want to learn: say it in your own words, as long or short as you like."
  :details "If something is unclear, a few questions follow, so the course begins where you are."
  :why "no course is there"
  :action '(command horizon-new-course))

(horizon-tips-define questions-wait
  :when (and (bound-and-true-p horizon--questions) 9)
  :where home :icon "flag" :again 1
  :text (format "The questions for the course you asked for still wait. %s shows them again; the course is planned from your answers."
                (horizon-tips-key 'horizon-resume-intake))
  :why "a course was asked for and its questions are open"
  :action '(command horizon-resume-intake))

(horizon-tips-define begin-a-course
  :when (and (horizon-tips-courses)
             (zerop (horizon-tips-lessons-done))
             (horizon-tips-course (lambda (_done _all ready) (> ready 0)))
             7)
  :where home :icon "compass" :again 2
  :text (format "\"%s\" is composed and not begun. Its first lesson is one click away on its card; the introduction says what it is for."
                (plist-get (horizon-tips-course (lambda (_done _all ready) (> ready 0))) :title))
  :why "courses are there and no lesson was done yet")

(horizon-tips-define go-on
  :when (let ((course (horizon-tips-course (lambda (done all _ready) (< 0 done all)))))
          (and course 4))
  :where home :icon "mountain" :again 3
  :text (let ((course (horizon-tips-course (lambda (done all _ready) (< 0 done all)))))
          (format "\"%s\" stands at %d of %d lessons. The next one is the filled button on its card."
                  (plist-get course :title) (plist-get course :done) (plist-get course :all)))
  :why "a course is begun and not finished")

(horizon-tips-define nearly-there
  :when (and (horizon-tips-course (lambda (done all _ready) (and (> done 0) (<= 1 (- all done) 2)))) 6)
  :where home :icon "target" :again 2
  :text (let* ((course (horizon-tips-course (lambda (done all _ready) (and (> done 0) (<= 1 (- all done) 2)))))
               (left (- (plist-get course :all) (plist-get course :done))))
          (format "Only %s of \"%s\" %s left."
                  (horizon-tips-count left "lesson" "lessons") (plist-get course :title)
                  (if (= left 1) "is" "are")))
  :details "What you learned in it stays alive through the reviews afterwards."
  :why "a course is nearly finished")

(horizon-tips-define what-follows
  :when (and (horizon-tips-course (lambda (done all _ready) (and (> all 0) (= done all))))
             (horizon-tips-unused-p 'horizon-views-suggest)
             3)
  :where home :icon "telescope"
  :text (format "\"%s\" is finished. %s asks the model what could be learned beyond the courses you have."
                (plist-get (horizon-tips-course (lambda (done all _ready) (and (> all 0) (= done all)))) :title)
                (horizon-tips-key 'horizon-views-suggest))
  :details "It asks the model once and shows what it suggests; a click on a suggestion makes the course."
  :why "a course is finished")

(horizon-tips-define compose-ahead
  :when (and (horizon-tips-course (lambda (_done all ready) (< 0 ready all)))
             (horizon-tips-unused-p 'horizon-compose-all)
             3)
  :icon "book"
  :text (let ((course (horizon-tips-course (lambda (_done all ready) (< 0 ready all)))))
          (format "%s of \"%s\" %s not composed yet. %s composes them all ahead; then the course works without the model."
                  (horizon-tips-count (- (plist-get course :all) (plist-get course :ready)) "lesson" "lessons")
                  (plist-get course :title)
                  (if (= 1 (- (plist-get course :all) (plist-get course :ready))) "is" "are")
                  (horizon-tips-key 'horizon-compose-all)))
  :details "It goes on beside your work, and you are told when it is done."
  :why "a course has lessons that are not composed"
  :action '(command horizon-compose-all))

(horizon-tips-define whole-course-offline
  :when (horizon-tips-course (lambda (done all ready) (and (> all 0) (= ready all) (< done all))))
  :icon "anchor" :again 30
  :text (format "\"%s\" is composed whole: it works without the network. Only asking the tutor needs the model."
                (plist-get (horizon-tips-course (lambda (done all ready) (and (> all 0) (= ready all) (< done all))))
                           :title))
  :why "every lesson of a course is composed")

(horizon-tips-define order-of-courses
  :when (and (>= (length (horizon-tips-courses)) 4)
             (horizon-tips-unused-p 'horizon-course-up 'horizon-course-down 'horizon-course-drop)
             3)
  :where home :icon "map"
  :text (format "With %d courses the order matters: <kbd>M-k</kbd> and <kbd>M-j</kbd> on a course move it up and down, and *Put in order* shows them all as lines to drag."
                (length (horizon-tips-courses)))
  :details "The order is remembered; a new course comes first."
  :why "several courses, and their order was never changed")

(horizon-tips-define learn-later
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-want)
             (null (plist-get (horizon-state) :todo)))
  :icon "note"
  :text (format "A topic that comes to mind can wait: %s notes it, and it stands on the home view until you make a course of it."
                (horizon-tips-key 'horizon-want))
  :why "nothing was ever noted for later"
  :action '(command horizon-want))

(horizon-tips-define later-waits
  :when (and (plist-get (horizon-state) :todo) 2)
  :where home :icon "lightbulb" :again 7
  :text (let ((topics (plist-get (horizon-state) :todo)))
          (format "%s under *Learn later* on the home view. A click on one makes the course."
                  (horizon-tips-count (length topics) "topic waits" "topics wait")))
  :why "topics were noted for later")

(horizon-tips-define removed-are-kept
  :when (and (ignore-errors (horizon-removed-courses)) (horizon-tips-unused-p 'horizon-removed))
  :icon "shield" :again 30
  :text (format "%s kept. %s lists them, to bring one back or to delete it for good."
                (horizon-tips-count (length (horizon-removed-courses)) "removed course is" "removed courses are")
                (horizon-tips-key 'horizon-removed))
  :why "courses were removed"
  :action '(go "removed"))

(horizon-tips-define give-a-course
  :when (and (> (horizon-tips-lessons-done) 2) (horizon-tips-unused-p 'horizon-export-course))
  :icon "globe" :again 30
  :text (format "A course is one Org file. %s writes it for someone else, without your progress and your notes."
                (horizon-tips-key 'horizon-export-course))
  :why "lessons were done and no course was ever given away"
  :action '(command horizon-export-course))

(horizon-tips-define take-a-course
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-import-course 'horizon-shelves))
  :icon "tree" :again 30
  :text (format "Courses others made can be taken in: %s takes a file, and %s shows shelves, git repositories of courses."
                (horizon-tips-key 'horizon-import-course) (horizon-tips-key 'horizon-shelves))
  :details "A course taken in gets a name of its own and begins without progress; one that brings Emacs Lisp asks first."
  :why "no course was ever taken in"
  :action '(go "shelves"))

(horizon-tips-define another-beginning
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-introduction-kinds 'horizon-introduction-as))
  :icon "dice"
  :text (format "A course can begin another way: half a minute, a story, a thing to play with, a paper to read. %s shows the beginnings."
                (horizon-tips-key 'horizon-introduction-kinds))
  :details "Which kind a new course begins with is learned from what you choose."
  :why "a course was never begun another way"
  :action '(command horizon-introduction-kinds))

;;;; Review

(horizon-tips-define review-due
  :when (let ((due (horizon-tips-due))) (and (> due 0) (+ 5 (min due 20))))
  :icon "clock" :again 1
  :text (format "%s due for review. %s goes through them, the longest due first."
                (horizon-tips-count (horizon-tips-due) "thing is" "things are")
                (if (eq (horizon-tips--where) 'home) "<kbd>r</kbd>" (horizon-tips-key 'horizon-review)))
  :details "A thing comes back shortly before you would forget it; answered then, it stays much longer."
  :seconds 25
  :why (format "%d due now" (horizon-tips-due))
  :action '(command horizon-review))

(horizon-tips-define review-in-rounds
  :when (and (>= (horizon-tips-due) 20) 6)
  :icon "hourglass" :again 3
  :text (format "%d things are due. A review takes at most 20 at a time, so short rounds do it: one now, one later."
                (horizon-tips-due))
  :why "more is due than one round takes")

(horizon-tips-define nothing-due
  :when (and (zerop (horizon-tips-due)) (> (horizon-tips-memories) 0))
  :where home :icon "leaf" :again 7
  :text (format "Nothing is due now. Each of the %d things you answered comes back when it is about to fade; the map of concepts shows which are next."
                (horizon-tips-memories))
  :why "nothing is due, and things are remembered"
  :action '(go "map"))

(horizon-tips-define how-often-reviews-come
  :when (>= (horizon-tips-memories) 30)
  :icon "brain" :again 60
  :text (format "A review comes when the chance to recall a thing falls to %d %%. The option `horizon-fsrs-retention` sets that: higher means more reviews."
                (round (* 100 (if (boundp 'horizon-fsrs-retention) horizon-fsrs-retention 0.9))))
  :why "enough is remembered for the number to matter"
  :action (list 'explain
                "What you answer is remembered with the day it is likely to fade, by the FSRS method. Each thing has a /stability/ $S$: the days after which the chance to recall it has fallen to 90 %. After $t$ days that chance is\n\n$$R(t) = \\left(1 + f \\cdot \\frac{t}{S}\\right)^{-w}$$\n\nwith $f$ and $w$ fixed by the method so that $R(S) = 0.9$.\n\n- Answered right, $S$ grows: the thing comes back after a longer while each time.\n- Missed, $S$ shrinks: it comes back soon.\n- `horizon-fsrs-retention` is the $R$ at which a thing is shown again: 0.9 from the start. At 0.95 there are about twice as many reviews; at 0.85 clearly fewer, and more misses.\n\n`M-x customize-option`, then `horizon-fsrs-retention`, sets it for good."))

(horizon-tips-define after-midnight
  :when (and (< (horizon-tips-hour) horizon-day-starts) (> (horizon-tips-days) 0))
  :icon "sun" :again 30
  :text (format "It is after midnight, and what you do now still counts for yesterday: a day begins at %d o'clock (`horizon-day-starts`)."
                horizon-day-starts)
  :why "it is between midnight and the hour a day begins")

;;;; In a lesson

(horizon-tips-define hints
  :when (and (> (horizon-tips-log 'answer) 0) (horizon-tips-unused-p 'horizon-session-hint))
  :icon "lightbulb"
  :text "In an exercise, <kbd>H</kbd> shows the next hint. One also comes by itself when nothing was answered for a while."
  :details (format "By itself after %s seconds; *Hints that come by themselves* in the settings changes that."
                   (mapconcat #'number-to-string
                              (if (consp (bound-and-true-p horizon-hint-delays)) horizon-hint-delays '(45 100))
                              " and "))
  :why "exercises were answered and a hint was never asked for")

(horizon-tips-define theory-again
  :when (and (> (horizon-tips-log 'answer) 0) (horizon-tips-unused-p 'horizon-session-theory))
  :icon "glasses"
  :text "While an exercise waits, <kbd>t</kbd> opens what was explained before in a window below it. There <kbd>p</kbd> and <kbd>n</kbd> walk through the steps and <kbd>q</kbd> closes."
  :why "the theory was never looked at again during an exercise")

(horizon-tips-define step-back
  :when (and (> (horizon-tips-lessons-done) 0) (horizon-tips-unused-p 'horizon-session-back))
  :icon "compass"
  :text "<kbd>b</kbd> in a lesson shows the step before exactly as you left it: answers stay answered and are not counted again. <kbd>c</kbd> leads forward."
  :why "the step before was never looked at again")

(horizon-tips-define lesson-anew
  :when (and (>= (horizon-tips-lessons-done) 2) (horizon-tips-unused-p 'horizon-session-anew))
  :icon "dice"
  :text "A lesson that was too easy or too hard can be composed anew: <kbd>R</kbd> in the lesson, or the buttons at its end: easier, harder, or as you say."
  :details "The version before is told to the model, so that easier has something to be easier than."
  :why "lessons were done and none was composed anew")

(horizon-tips-define lesson-in-your-words
  :when (and (>= (horizon-tips-lessons-done) 3) (horizon-tips-unused-p 'horizon-lesson-customize))
  :icon "pencil"
  :text "One thing about a lesson can be changed in your words while the rest stays: <kbd>C</kbd> in the lesson, or *Customize…* at its end."
  :details "The lesson stays as it is until the changed one has come; what it was before is kept."
  :why "no lesson was ever customized")

(horizon-tips-define numbers-choose
  :when (and (> (horizon-tips-log 'answer) 3) 1)
  :icon "key" :again 45
  :text "The options of an exercise have numbers: <kbd>1</kbd> to <kbd>9</kbd> choose without the mouse, <kbd>c</kbd> checks, and <kbd>c</kbd> again goes on."
  :why "exercises are answered")

(horizon-tips-define sliders-back
  :when (> (horizon-tips-lessons-done) 1)
  :icon "gear" :again 45
  :text "A slider or a choice you changed shows a small mark after it: a click on the mark puts that one back, <kbd>0</kbd> puts all of them back."
  :why "lessons with sliders may have been changed")

(horizon-tips-define leave-and-return
  :when (and (horizon-tips-courses) (zerop (horizon-tips-lessons-done)))
  :icon "anchor" :again 30
  :text "A lesson can be left at any step with <kbd>q</kbd>: it waits where it was left, with every answer as you gave it."
  :why "no lesson was finished yet")

;;;; Asking

(horizon-tips-define ask-anything
  :when (and (horizon-tips-courses)
             (horizon-tips-unused-p 'horizon-ask 'horizon-ask-explain 'horizon-ask-own 'horizon-ask-this)
             4)
  :icon "magnifier"
  :text "Anything on screen can be asked about: <kbd>a</kbd> in a lesson, or a right click on a sentence, a bar of a chart, an answer marked wrong."
  :details "You say only what you want to know; the course, the step, what you answered and the thing you point at go along by themselves."
  :why "the tutor was never asked")

(horizon-tips-define ask-outside
  :when (horizon-tips-unused-p 'horizon-ask-this)
  :icon "binoculars"
  :text (format "The tutor also answers outside Horizon: %s asks about the region, or the thing at point, in any buffer."
                (horizon-tips-key 'horizon-ask-this))
  :why "the tutor was never asked from another buffer")

(horizon-tips-define keep-an-answer
  :when (and (> (+ (horizon-tips-used 'horizon-ask) (horizon-tips-used 'horizon-ask-explain)
                   (horizon-tips-used 'horizon-ask-own))
                0)
             (horizon-tips-unused-p 'horizon-ask-keep))
  :icon "note"
  :text "An answer of the tutor worth keeping: <kbd>K</kbd> writes it into the course file, where it is there without the model. <kbd>[</kbd> and <kbd>]</kbd> go through the answers."
  :why "the tutor was asked and no answer was kept")

(horizon-tips-define more-than-explaining
  :when (and (> (horizon-tips-used 'horizon-ask-explain) 1)
             (horizon-tips-unused-p 'horizon-ask-test 'horizon-ask-picture 'horizon-ask-example))
  :icon "puzzle"
  :text "Besides explaining, the tutor can test you on what you point at, show it as a picture, or give another example: the menu of a place has them all."
  :why "only explanations were asked for so far")

(horizon-tips-define ask-follows-up
  :when (> (+ (horizon-tips-used 'horizon-ask) (horizon-tips-used 'horizon-ask-own)) 0)
  :icon "brain" :again 45
  :text "One conversation belongs to each lesson: a later question builds on the earlier ones, so /and why?/ is enough."
  :why "the tutor is being asked")

(horizon-tips-define embark-asks
  :when (and (featurep 'embark) (horizon-tips-courses) (horizon-tips-unused-p 'horizon-ask-dispatch))
  :icon "lightning" :again 45
  :text "Embark works on the places of a lesson too: act on one, then <kbd>H</kbd> asks the tutor about it."
  :why "embark is loaded here")

(horizon-tips-define a-tutor-of-your-own
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-new-tutor)
             (null (and (fboundp 'horizon-tutors) (ignore-errors (horizon-tutors)))))
  :icon "cap"
  :text (format "Who answers can be someone: a tutor with a role, a manner and a knowledge base it draws on first. %s makes one from your words."
                (horizon-tips-key 'horizon-new-tutor))
  :details "A file or a region can be handed over as what it knows. A tutor is an Org file made to be read and changed."
  :why "there is no tutor of your own"
  :action '(command horizon-new-tutor))

(horizon-tips-define choose-who-answers
  :when (and (fboundp 'horizon-tutors) (> (length (ignore-errors (horizon-tutors))) 1)
             (horizon-tips-unused-p 'horizon-choose-tutor))
  :icon "chess"
  :text (format "%d tutors are there. %s chooses who answers from now on."
                (length (horizon-tutors)) (horizon-tips-key 'horizon-choose-tutor))
  :why "several tutors, and none was ever chosen"
  :action '(command horizon-choose-tutor))

;;;; About the learner

(horizon-tips-define say-who-you-are
  :when (and (null (horizon-about)) (horizon-tips-unused-p 'horizon-introduce-yourself) 4)
  :icon "heart" :again 21
  :text (format "Lessons take their examples from what you do and like, if they know it. %s tells Horizon who you are; all of it is optional."
                (horizon-tips-key 'horizon-introduce-yourself))
  :why "nothing is known about the learner"
  :action '(command horizon-introduce-yourself))

(horizon-tips-define note-about-yourself
  :when (and (zerop (horizon-tips-notes)) (horizon-tips-unused-p 'horizon-remember))
  :icon "note"
  :text (format "A sentence about what you know already or how you like things explained goes with every request from then on: %s notes it."
                (horizon-tips-key 'horizon-remember))
  :why "no note about the learner is there"
  :action '(command horizon-remember))

(horizon-tips-define what-is-remembered
  :when (and (> (horizon-tips-notes) 0) (horizon-tips-unused-p 'horizon-notebook))
  :icon "book"
  :text (format "Horizon remembers %s about you. %s shows them, to correct, to forget and to bring back."
                (horizon-tips-count (horizon-tips-notes) "thing" "things")
                (horizon-tips-key 'horizon-notebook))
  :details "Whether the model may note things by itself is a switch there."
  :why "notes are there and were never looked at"
  :action '(go "notebook"))

;;;; The model

(horizon-tips-define what-it-took
  :when (and (>= (horizon-tips-log 'request) 5) (horizon-tips-unused-p 'horizon-usage))
  :icon "chart"
  :text (format "The model was asked %d times for you so far. %s adds up tokens, time and what it would have cost, by day, by course and by kind."
                (horizon-tips-log 'request) (horizon-tips-key 'horizon-usage))
  :details "*Where the time goes* in the same view says what is slow before anything is changed for speed."
  :why "requests were made and what they took was never looked at"
  :action '(go "usage"))

(horizon-tips-define which-model
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-select-model))
  :icon "atom" :again 30
  :text (format "Everything is made and answered with %s now. %s chooses another, for all of Horizon; @model: in a prompt does it for one request."
                (horizon-model-id) (horizon-tips-key 'horizon-select-model))
  :why "the model was never chosen"
  :action '(command horizon-select-model))

(horizon-tips-define how-hard-it-thinks
  :when (and (>= (horizon-tips-log 'request) 3) (horizon-tips-unused-p 'horizon-select-effort))
  :icon "lightning" :again 30
  :text (format "How hard the model thinks is %s. %s sets it: lower is faster, higher more careful."
                (if horizon-effort (format "set to %s" horizon-effort) "left to the agent")
                (horizon-tips-key 'horizon-select-effort))
  :why "the effort was never chosen"
  :action '(command horizon-select-effort))

(horizon-tips-define lessons-at-a-time
  :when (>= (horizon-tips-log 'request) 10)
  :icon "gear" :again 45
  :text (format "%s composed at a time. One, two or four: *Lessons composed at a time* in the settings."
                (horizon-tips-count (if (numberp (bound-and-true-p horizon-author-width)) horizon-author-width 2)
                                    "lesson is" "lessons are"))
  :details "More at a time finishes a course sooner; each single lesson takes as long as before."
  :why "many requests were made"
  :action '(go "settings"))

(horizon-tips-define while-it-is-made
  :when 5
  :where wait :icon "hourglass" :again 2
  :text (format "Composing goes on beside your work: you can leave this view. The mode line says what is being made, and %s shows every request."
                (horizon-tips-key 'horizon-progress))
  :why "something is being made"
  :action '(command horizon-progress))

(horizon-tips-define thinking-first
  :when 2
  :where wait :icon "brain" :again 5
  :text "Most of a wait is the model thinking before its first word; then it writes quickly. *Where the time goes* in what the model took shows both."
  :why "something is being made"
  :action '(go "usage"))

;;;; Writing to the model

(horizon-tips-define keywords-in-a-prompt
  :when (horizon-tips-courses)
  :icon "key" :again 30
  :text "Where Horizon asks for your words, <kbd>@</kbd> completes keywords: `@file:PATH` hands a file over as material, `@lang:` sets the language, `@scope:deep` the size of a course."
  :why "prompts are written")

(horizon-tips-define prompt-in-a-buffer
  :when (horizon-tips-courses)
  :icon "terminal" :again 45
  :text "A long wish is easier in a buffer of its own: <kbd>C-c '</kbd> while Horizon asks for words, then <kbd>C-c C-c</kbd> takes it and <kbd>C-c C-k</kbd> throws it away."
  :why "prompts are written")

(horizon-tips-define earlier-prompts
  :when (>= (horizon-tips-log 'request) 4)
  :icon "clock" :again 45
  :text "Earlier prompts come back where Horizon asks for words: <kbd>C-r</kbd> picks one, <kbd>M-p</kbd> and <kbd>M-n</kbd> go through them."
  :why "several prompts were written")

(horizon-tips-define something-to-read
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-write-material)
             (zerop (horizon-tips-materials)))
  :icon "book"
  :text (format "Something to read about anything: %s has it written as you ask for it, as an Org file or, with @pdf, as a PDF."
                (horizon-tips-key 'horizon-write-material))
  :why "nothing was ever written to read"
  :action '(command horizon-write-material))

(horizon-tips-define written-for-you
  :when (and (> (horizon-tips-materials) 0) (horizon-tips-unused-p 'horizon-open-material))
  :icon "glasses"
  :text (format "%s written for you to read %s ready: %s opens one."
                (horizon-tips-count (horizon-tips-materials) "thing" "things")
                (if (= 1 (horizon-tips-materials)) "lies" "lie")
                (horizon-tips-key 'horizon-open-material))
  :why "things to read lie ready and were never opened this way"
  :action '(command horizon-open-material))

;;;; The views

(horizon-tips-define the-map
  :when (and (>= (length (ignore-errors (horizon-concepts))) 5) (horizon-tips-unused-p 'horizon-map))
  :icon "map"
  :text (format "The concepts of your courses hang together. %s shows them as a graph: what is learned, what is due, what can come next."
                (horizon-tips-key 'horizon-map))
  :why "concepts are there and the map was never opened"
  :action '(go "map"))

(horizon-tips-define moving-in-a-graph
  :when (> (horizon-tips-used 'horizon-map) 0)
  :icon "compass" :again 45
  :text "In a graph, <kbd>+</kbd> and <kbd>-</kbd> come nearer and step back, <kbd>=</kbd> shows the whole of it, and Shift with an arrow moves the view. A click chooses a node."
  :why "the map of concepts is used")

(horizon-tips-define day-by-day
  :when (and (>= (horizon-tips-days) 2) (horizon-tips-unused-p 'horizon-timeline))
  :icon "clock"
  :text (format "What you did on each of your %d days is kept: %s shows it day by day."
                (horizon-tips-days) (horizon-tips-key 'horizon-timeline))
  :why "there are days to look back on"
  :action '(go "timeline"))

(horizon-tips-define how-learning-goes
  :when (and (>= (horizon-tips-lessons-done) 3) (horizon-tips-unused-p 'horizon-analytics))
  :icon "chart"
  :text (format "After %d lessons there is something to see: %s shows how learning goes and how well the lessons were composed."
                (horizon-tips-lessons-done) (horizon-tips-key 'horizon-analytics))
  :why "lessons were done and the analytics never opened"
  :action '(go "analytics"))

(horizon-tips-define how-points-came-about
  :when (and (> (horizon-tips-xp) 0) (not (eq (bound-and-true-p horizon-gamification) 'off))
             (horizon-tips-unused-p 'horizon-points))
  :icon "star"
  :text (format "Level %d, with %d points. %s shows how they came about: day by day, and on which weekdays and at which hours you do most."
                (car (horizon-level (horizon-tips-xp))) (horizon-tips-xp) (horizon-tips-key 'horizon-points))
  :details "The level on the home view can be clicked too. It is worked out from what is recorded anyway and asks no model."
  :why "points are there and how they came about was never looked at"
  :action '(go "points"))

(horizon-tips-define parts-to-try
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-gallery))
  :icon "puzzle" :again 30
  :text (format "Lessons are composed from parts: sliders, plots, graphs, exercises. %s shows every one live, to try out."
                (horizon-tips-key 'horizon-gallery))
  :why "the parts were never looked at"
  :action '(go "parts"))

(horizon-tips-define the-manual
  :when (horizon-tips-unused-p 'horizon-info)
  :icon "book" :again 30
  :text (format "Horizon has a manual inside Emacs: %s opens it, with every key, every command and every option."
                (horizon-tips-key 'horizon-info))
  :why "the manual was never opened"
  :action '(go "manual"))

(horizon-tips-define where-things-lie
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-itself))
  :icon "anchor" :again 45
  :text (format "Where your courses, your notes and the log lie on disk is said in one view: %s."
                (horizon-tips-key 'horizon-itself))
  :why "that view was never opened"
  :action '(go "itself"))

(horizon-tips-define everything-here
  :when t
  :icon "key" :again 30
  :text "<kbd>?</kbd> in any view of Horizon shows everything that can be done there, with its keys; <kbd>m</kbd> opens the menu of what the cursor is on."
  :why "it holds everywhere")

(horizon-tips-define under-the-mouse
  :when (display-graphic-p)
  :icon "magnifier" :again 30
  :text "Every place says under the mouse what a click and a right click do. Figures have places inside: a bar, a point of a curve, a day of a calendar."
  :why "this Emacs has a mouse")

(horizon-tips-define in-a-terminal
  :when (not (display-graphic-p))
  :icon "terminal" :again 60
  :text "In a terminal, pictures become text. In a graphical frame the same lessons show plots and graphs one can point at."
  :why "this Emacs runs in a terminal")

;;;; How it is for you

(horizon-tips-define how-much-of-a-game
  :when (not (plist-member (plist-get (horizon-state) :prefs) :gamification))
  :icon "dice" :again 30
  :text "How much of a game Horizon is, is yours to say: nothing counted, points and a level, or also days in a row. It is *How much of a game* in the settings."
  :why "it was left as it came"
  :action '(go "settings"))

(horizon-tips-define days-in-a-row
  :when (and (horizon-streaks-p) (>= (horizon-streak (horizon-active-days)) 3))
  :icon "sun" :again 30
  :text (format "%d days in a row. If counting them presses more than it helps, *Days in a row* in the settings shows them nowhere."
                (horizon-streak (horizon-active-days)))
  :why "days in a row are counted and shown"
  :action '(go "settings"))

(horizon-tips-define a-mascot
  :when (not (horizon-pref :mascot))
  :where home :icon "star" :again 30
  :text "A mascot can keep you company on the home view. Twelve come along, drawn already, and one can be drawn as you describe it: the settings have them."
  :why "no mascot is shown"
  :action '(go "settings"))

(horizon-tips-define mascot-in-your-words
  :when (and (horizon-pref :mascot) (horizon-tips-unused-p 'horizon-mascot-customize 'horizon-mascot-make))
  :where home :icon "pencil" :again 30
  :text "The mascot can be changed in your words: a hat, another colour, another temper. `M-x horizon-mascot-customize`; the one before is kept."
  :why "a mascot is shown and was never changed"
  :action '(command horizon-mascot-customize))

(horizon-tips-define icons-of-courses
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-icons))
  :icon "palette" :again 30
  :text (format "Every course has an icon drawn for it. %s shows it and what it could be instead; icons move while the mouse is on them."
                (horizon-tips-key 'horizon-icons))
  :why "the icons were never looked at"
  :action '(command horizon-icons))

(horizon-tips-define course-in-your-words
  :when (and (horizon-tips-courses) (horizon-tips-unused-p 'horizon-course-customize))
  :icon "pencil"
  :text (format "A course can be changed in your own words: more, less, another order, a unit on something it lacks. *Customize…* on its card%s."
                (if (bound-and-true-p strata-record-mode) "; strata keeps what it was before" ""))
  :details "A lesson that stays as it was planned keeps what was composed for it and what you did in it."
  :why "no course was ever customized")

(horizon-tips-define lisp-in-lessons
  :when (and (horizon-tips-courses) (not (plist-member (plist-get (horizon-state) :prefs) :lisp)))
  :icon "code" :again 60
  :text "Lessons may bring Emacs Lisp, which lets them practise in real buffers. *Emacs Lisp in lessons* in the settings switches that off."
  :why "it was left as it came"
  :action '(go "settings"))

(horizon-tips-define tips-are-kept
  :when (and (>= (length (horizon-tips-shown 12)) 10) (horizon-tips-unused-p 'horizon-tips-timeline))
  :icon "clock" :again 30
  :text "Every tip that was shown is kept, with why it was shown and what you did with it. *Useful* and *Not for me* teach the one who makes them."
  :why "tips were shown and their timeline never opened"
  :action '(go "tips"))

(horizon-tips-define fewer-tips
  :when (and (eq (horizon-tips-wanted) 'all)
             (let ((taken (horizon-tips--taken (horizon-tips-impressions 30))))
               (>= (alist-get "turned down" taken 0 nil #'equal) 5)))
  :icon "gear" :again 30
  :text "Tips can be shown on waits only, or not at all: *Tips* in the settings. The menu of a tip has *Never one like this* for a single one."
  :why "several tips were turned down lately"
  :action '(go "settings"))

;;;; On the overviews

;; Each of these is for one view and is about what that view shows.  They
;; weigh 6: on their view they come before what fits anywhere, and after
;; what presses.

(horizon-tips-define on-progress
  :when 6 :where progress :icon "gear" :again 20
  :text "Lessons are composed ahead of you. This view shows the requests that wait or run and how far each course is composed: a lesson that is there opens at once."
  :details "How many lessons are composed at a time is a setting."
  :why "this view shows what is being made"
  :action '(go "settings"))

(horizon-tips-define on-usage-cache
  :when (and (> (horizon-tips-log 'request) 3) 6) :where usage :icon "chart" :again 30
  :text "*From the cache* is the part of a request the model had read before. The higher it is, the sooner the first word comes: questions asked in a row in one lesson keep it high."
  :why "this view shows what the model took")

(horizon-tips-define on-usage-effort
  :when (and (> (horizon-tips-log 'request) 3) 6) :where usage :icon "clock" :again 30
  :text (format "*First word after* is the time the model thinks before it writes. A lower effort shortens it, a higher one makes what is written more careful: %s."
                (horizon-tips-key 'horizon-select-effort))
  :why "this view shows how long the model takes"
  :action '(command horizon-select-effort))

(horizon-tips-define on-points
  :when 6 :where points :icon "star" :again 30
  :text "Points come from what you answer and finish. Whether anything is counted at all is yours to say: *How much of a game* in the settings."
  :why "this view shows the points"
  :action '(go "settings"))

(horizon-tips-define on-analytics
  :when (and (> (horizon-tips-lessons-done) 0) 6) :where analytics :icon "target" :again 30
  :text "*Right at the first try* tells whether lessons fit: far below two thirds they are too hard, near all of it too easy. <kbd>R</kbd> in a lesson composes it anew, easier or harder."
  :why "this view shows how learning goes")

(horizon-tips-define on-timeline
  :when (and (> (horizon-tips-days) 0) 6) :where timeline :icon "clock" :again 30
  :text (format "A day here begins at %d o'clock, not at midnight (`horizon-day-starts`): what is done late at night counts for the day it belongs to."
                horizon-day-starts)
  :why "this view shows the days")

(horizon-tips-define on-map
  :when (and (> (horizon-tips-memories) 0) 6) :where map :icon "compass" :again 30
  :text "Every node is a concept of your courses. <kbd>+</kbd> and <kbd>-</kbd> come nearer and step back, <kbd>=</kbd> shows all of it; a right click on a node asks the tutor about that concept."
  :why "this view shows the map of concepts")

(horizon-tips-define on-notebook
  :when 6 :where notebook :icon "book" :again 30
  :text "What stands here goes along with every request, so that lessons are written for you. *Forget* takes a line out; it stays under Forgotten and can be remembered again."
  :why "this view shows what Horizon remembers about you")

(horizon-tips-define on-settings
  :when 6 :where settings :icon "gear" :again 45
  :text "Every choice here holds at once and is kept. What a choice changes is said under the mouse, or with the keyboard on it: <kbd>TAB</kbd> goes from one to the next."
  :why "this view shows the settings")

(horizon-tips-define on-parts
  :when 6 :where parts :icon "puzzle" :again 45
  :text "Every lesson is made of these parts, chosen anew each time. A wish names them: /more plots, fewer quizzes/ under *How should every lesson be* in the settings."
  :why "this view shows the parts lessons are made of"
  :action '(go "settings"))

(horizon-tips-define on-shelves
  :when 6 :where shelves :icon "book" :again 45
  :text "A shelf is a git repository of courses others wrote. A course taken from one is yours: your answers and your notes stay with you, and the shelf is never written to."
  :why "this view shows the shelves")

(horizon-tips-define on-removed
  :when 6 :where removed :icon "leaf" :again 45
  :text "A removed course keeps what you did in it. *Bring back* puts it among your courses again; only *Delete for good* deletes its file."
  :why "this view shows the courses that were removed")

(horizon-tips-define ask-about-a-tip
  :when (and (>= (length (horizon-tips-shown 8)) 6)
             (not (cl-some (lambda (entry) (equal (plist-get entry :reaction) "asked about it"))
                           (horizon-tips-shown 60))))
  :icon "lightbulb" :again 30
  :text "A tip that leaves a question open can be asked about: *Ask* on it has the tutor explain it, say it more simply or show it, with the tip and the view told along."
  :why "tips were shown and none was asked about")

(horizon-tips-define the-number-beside-the-level
  :when (and (> (horizon-tips-lessons-done) 0) (not (eq (horizon-pref :insights) 'off)) 3)
  :where home :icon "chart" :again 30
  :text (format "Right of the level stands one number about your own learning, and another after a while: what was, what it suggests, what is to be expected. A click shows what is behind it; %s shows them all, with every number they come from."
                (horizon-tips-key 'horizon-insights))
  :why "lessons were done, so there are numbers to read"
  :action '(go "insights"))

(horizon-tips-define insights-view
  :when 6
  :where insights :icon "chart" :again 20
  :text "*What can be said now* lists every number Horizon reckons itself; the one on the home view is taken from these in turn. *All the numbers* at the bottom is what the agent reads before it writes one of its own."
  :why "this view shows where the insights come from")

(horizon-tips-define matches-on-cards
  :when (and (> (horizon-tips-lessons-done) 1) 3)
  :where home :icon "heart" :again 30
  :text (format "What could you learn next? %s shows courses that could suit you, one card at a time: no, later, or create it. An agent finds them from what you learn and what you work with."
                (horizon-tips-key 'horizon-matches))
  :why "lessons were done; what comes next can be looked for"
  :action '(go "matches"))

(horizon-tips-define matches-how-they-learn
  :when 6
  :where matches :icon "heart" :again 20
  :text "The cards learn from you: how long you look, what you open (<kbd>d</kbd>) and ask about (<kbd>a</kbd>), and what you decide. *Instructions…* says in words what you want to see; a click on a concept asks for more toward it."
  :why "this view shows the cards")

(provide 'horizon-tips-own)
;;; horizon-tips-own.el ends here
