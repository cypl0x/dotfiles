;;; horizon-usage.el --- What the model took, in depth  -*- lexical-binding: t; -*-

;;; Commentary:

;; Everything Horizon has the model do is a request, and every request that
;; came back is in the log with its time, its tokens and what it would have
;; cost at the prices of the paid interface.  This file reads the log and
;; says where all of it went: by what it was for, by model, by course, by
;; day; of what the requests were made (instructions, what the learner said
;; about themselves, material, the words); how fast the model was; which
;; requests were the largest; and what is still to come for the courses that
;; are not whole.
;;
;; `horizon-usage-report' is the numbers, a plist, with no view around it.
;; `horizon-usage' shows them.  Nothing here asks the model anything.

;;; Code:

(require 'cl-lib)
(require 'horizon-author)
(require 'horizon-views)

(defvar horizon-usage-span nil
  "How many days back `horizon-usage' looks; nil: since the beginning.")

(defconst horizon-usage--spans '((1 . "Today") (7 . "7 days") (30 . "30 days") (nil . "Since the beginning"))
  "The spans one can look at, and their words.")

(defconst horizon-usage--parts
  '((:instructions "Instructions" "what Horizon tells the model about the work: the parts there are, the form of the answer")
    (:about "About you" "what you said about yourself; it goes with every request")
    (:material "Material" "files, buffers and passages handed over")
    (:words "Words" "the wish, and what Horizon knows that bears on it: the plan, what you got wrong, what you asked"))
  "Of what a request is made: the key, its name, and what it is.")

(defun horizon-usage--middle (numbers)
  "The middle one of NUMBERS, or nil without any."
  (when-let* ((sorted (sort (copy-sequence (delq nil (copy-sequence numbers))) #'<)))
    (nth (/ (length sorted) 2) sorted)))

(defun horizon-usage-worth (amount)
  "AMOUNT of dollars in words: cents where it is little."
  (cond ((or (null amount) (zerop amount)) "$0")
        ((< amount 0.1) (format "$%.3f" amount))
        (t (format "$%.2f" amount))))

(defun horizon-usage--day (time) (format-time-string "%Y-%m-%d" time))

(defun horizon-usage-groups (events key)
  "EVENTS by what KEY says of each: a list of (NAME . USAGE), the dearest first.
KEY is a key of an event or a function of it.  USAGE is as of
`horizon-author-usage', with :middle, the middle time of one, in addition."
  (let (groups)
    (dolist (event events)
      (let* ((name (if (functionp key) (funcall key event) (plist-get event key)))
             (cell (or (assoc name groups) (car (push (list name) groups)))))
        (push event (cdr cell))))
    (sort (mapcar (lambda (cell)
                    (cons (car cell)
                          (append (horizon-author-usage (cdr cell))
                                  (list :middle (horizon-usage--middle
                                                 (mapcar (lambda (event) (plist-get event :seconds)) (cdr cell)))))))
                  groups)
          (lambda (a b)
            (let ((worth-a (plist-get (cdr a) :equivalent)) (worth-b (plist-get (cdr b) :equivalent)))
              (if (= worth-a worth-b)
                  (> (+ (plist-get (cdr a) :input) (plist-get (cdr a) :output))
                     (+ (plist-get (cdr b) :input) (plist-get (cdr b) :output)))
                (> worth-a worth-b)))))))

(defun horizon-usage-report (events &optional days now)
  "What the requests among EVENTS took, a plist.  EVENTS are those of the log.
With DAYS only those of the last DAYS days count, today being the first;
NOW is the time it is.  :sum is all of them as of `horizon-author-usage';
:by-purpose, :by-model and :by-course are lists of (NAME . USAGE);
:days is a list of (DAY . USAGE), oldest first, for every day of the span;
:parts is a plist of the characters sent, by what they were; :largest the
dearest requests; :first the middle time to the first word; :speed tokens
written a second; :times where the time went (`horizon-usage-times');
:a-day what a day was worth over the last seven."
  (let* ((now (or now (float-time)))
         (all (seq-filter (lambda (event) (eq (plist-get event :what) 'request)) events))
         (from (and days (- (float-time (encode-time (append '(0 0 0) (nthcdr 3 (decode-time now)))))
                            (* 86400 (1- days)))))
         (requests (if from (seq-filter (lambda (event) (>= (or (plist-get event :time) 0) from)) all) all))
         (by-day (horizon-usage-groups requests (lambda (event) (horizon-usage--day (plist-get event :time)))))
         (first-day (cond (from) (requests (apply #'min (mapcar (lambda (event) (plist-get event :time)) requests)))))
         (week (seq-filter (lambda (event) (>= (or (plist-get event :time) 0) (- now (* 7 86400)))) all))
         (parts (let (sum)
                  (dolist (event requests)
                    (dolist (part horizon-usage--parts)
                      (setq sum (plist-put sum (car part)
                                           (+ (or (plist-get sum (car part)) 0)
                                              (or (plist-get (plist-get event :parts) (car part)) 0))))))
                  sum))
         (ok (seq-filter (lambda (event) (plist-get event :ok)) requests))
         (seconds (apply #'+ (mapcar (lambda (event) (or (plist-get event :seconds) 0)) ok)))
         (written (apply #'+ (mapcar (lambda (event) (or (plist-get event :output) 0)) ok))))
    (list :sum (horizon-author-usage (or requests (list nil)))
          :by-purpose (horizon-usage-groups requests :purpose)
          :by-model (horizon-usage-groups requests (lambda (event) (horizon-model-label (plist-get event :model))))
          :by-course (horizon-usage-groups (seq-filter (lambda (event) (plist-get event :course)) requests) :course)
          :days (and first-day
                     ;; Every day of the span, also those nothing was asked on; at most sixty.
                     (let* ((count (min 60 (1+ (floor (- now first-day) 86400)))) days)
                       (dotimes (n count)
                         (let ((day (horizon-usage--day (- now (* 86400 n)))))
                           (push (cons day (or (cdr (assoc day by-day)) (horizon-author-usage (list nil)))) days)))
                       days))
          :parts parts
          :largest (seq-take (sort (copy-sequence requests)
                                   (lambda (a b) (> (or (plist-get a :equivalent) 0) (or (plist-get b :equivalent) 0))))
                             8)
          :first (horizon-usage--middle (mapcar (lambda (event) (plist-get event :first-token)) ok))
          :speed (and (> seconds 0) (> written 0) (/ written seconds))
          :times (horizon-usage-times requests)
          :a-day (/ (plist-get (horizon-author-usage (or week (list nil))) :equivalent) 7.0))))

(defun horizon-usage-times (events)
  "Where the time of the requests among EVENTS went, by what they were for.
A list of plists, those that took most altogether first: :purpose, :count,
:seconds (all of them together), :middle (one), :first (the middle time to
the first word: the model thinks, nothing is seen), :writing (the middle
time from then on), :output (the middle tokens written, thinking included),
:written (the middle characters of the answer, where that was noted) and
:beside (how many other requests were under way, on average)."
  (let (groups)
    (dolist (event events)
      (when (and (eq (plist-get event :what) 'request) (plist-get event :ok) (plist-get event :seconds))
        (push event (alist-get (plist-get event :purpose) groups nil nil #'equal))))
    (sort (mapcar
           (lambda (group)
             (let* ((of (lambda (key) (delq nil (mapcar (lambda (event) (plist-get event key)) (cdr group)))))
                    (beside (funcall of :beside)))
               (list :purpose (car group) :count (length (cdr group))
                     :seconds (apply #'+ (funcall of :seconds))
                     :middle (horizon-usage--middle (funcall of :seconds))
                     :first (horizon-usage--middle (funcall of :first-token))
                     :writing (horizon-usage--middle
                               (delq nil (mapcar (lambda (event)
                                                   (and (plist-get event :first-token)
                                                        (max 0 (- (plist-get event :seconds) (plist-get event :first-token)))))
                                                 (cdr group))))
                     :output (horizon-usage--middle (funcall of :output))
                     :written (horizon-usage--middle (funcall of :written))
                     :beside (and beside (/ (apply #'+ beside) (float (length beside)))))))
           groups)
          (lambda (a b) (> (plist-get a :seconds) (plist-get b :seconds))))))

(defun horizon-usage-to-come (events)
  "What the lessons not composed yet will take, by what lessons took so far.
EVENTS are those of the log.  A list of plists :course :title :missing
:worth :seconds, for every course that is not whole; :worth and :seconds
are nil while no lesson was composed here yet."
  (let* ((lessons (seq-filter (lambda (event) (and (eq (plist-get event :what) 'request)
                                                   (equal (plist-get event :purpose) "a lesson")))
                              events))
         (composed (cl-count-if (lambda (event) (and (eq (plist-get event :what) 'composed)
                                                     (eq (plist-get event :kind) 'lesson)))
                                events))
         (sum (horizon-author-usage (or lessons (list nil))))
         ;; A lesson is often more than one request: one that is mended counts whole.
         (each (and lessons (> composed 0) (/ (plist-get sum :equivalent) (float composed))))
         (time (and lessons (> composed 0) (/ (plist-get sum :seconds) (float composed)))))
    (delq nil
          (mapcar (lambda (course)
                    (let* ((outlook (horizon-author-outlook course))
                           (missing (- (plist-get outlook :all) (plist-get outlook :ready))))
                      (when (> missing 0)
                        (list :course (plist-get course :id) :title (plist-get course :title) :missing missing
                              :worth (and each (* each missing)) :seconds (and time (* time missing))))))
                  (horizon-courses)))))

(defun horizon-usage--rows (groups whole &optional name)
  "GROUPS of `horizon-usage-groups' as rows of a table; WHOLE is the worth of all.
NAME makes the words of a group's name."
  (mapcar (lambda (group)
            (let ((usage (cdr group)))
              (list (format "%s" (if name (funcall name (car group)) (or (car group) "–")))
                    (plist-get usage :count)
                    (horizon--tokens (plist-get usage :input))
                    (horizon--tokens (plist-get usage :output))
                    (horizon-views--share (plist-get usage :cached) (plist-get usage :input))
                    (horizon--span (plist-get usage :middle))
                    (horizon-usage-worth (plist-get usage :equivalent))
                    (horizon-views--share (plist-get usage :equivalent) whole))))
          groups))

(defconst horizon-usage--columns '("" "Requests" "In" "Out" "From the cache" "One takes" "Worth" "Of all")
  "The columns of a table of groups.")

(defun horizon-usage--course-title (id)
  (or (ignore-errors (plist-get (horizon-course id) :title)) (format "%s (no longer here)" id)))

;;;###autoload
(defun horizon-usage ()
  "Show what the model took for Horizon, in depth.
Tokens, time and what it would have cost at the prices of the paid
interface: all of it, by day, by what it was for, by model and by course;
of what the requests were made; how fast the model was; the largest
requests; and what the lessons not composed yet will take."
  (interactive)
  (let* ((events (horizon-log-events))
         (report (horizon-usage-report events horizon-usage-span))
         (sum (plist-get report :sum))
         (whole (plist-get sum :equivalent))
         (days (plist-get report :days))
         (parts (plist-get report :parts))
         (sent (apply #'+ (mapcar (lambda (part) (or (plist-get parts (car part)) 0)) horizon-usage--parts)))
         (to-come (horizon-usage-to-come events))
         (limit (bound-and-true-p familiar-agent-rate-limit)))
    (horizon-views--show
     "What the model took" #'horizon-usage
     `((:type text
        :props (:tone dim
                :text "Every request Horizon sent, with its tokens and its time. Worth is what it would have cost at the prices of the paid interface; Horizon asks through the agent, so the subscription pays and none of it is billed."))
       (:type row :children
        ,(mapcar (lambda (span)
                   `(:type button :props (:label ,(cdr span) :action (emit usage-span ,(car span))
                                          ,@(when (equal (car span) horizon-usage-span) '(:tone good))
                                          :info ,(if (car span) (format "Only the requests of the last %s"
                                                                        (if (= (car span) 1) "day" (format "%d days" (car span))))
                                                   "Every request there ever was"))))
                 horizon-usage--spans))
       ,(horizon--usage-stats sum)
       ,@(if (zerop (plist-get sum :count))
             '((:type text :props (:tone dim :text "No request came back in this time.")))
           `((:type row :children
              ((:type stat :props (:label "A request" :value ,(horizon-usage-worth (/ whole (float (plist-get sum :count))))
                                   :note ,(format "and %s tokens in, %s out"
                                                  (horizon--tokens (/ (plist-get sum :input) (plist-get sum :count)))
                                                  (horizon--tokens (/ (plist-get sum :output) (plist-get sum :count))))))
               (:type stat :props (:label "From the cache" :value ,(horizon-views--share (plist-get sum :cached) (plist-get sum :input))
                                   :note "of what went in; that part is cheap"))
               (:type stat :props (:label "First word after" :value ,(if (plist-get report :first) (horizon--span (plist-get report :first)) "–")
                                   :note "the middle one"))
               (:type stat :props (:label "The model writes" :value ,(if (plist-get report :speed) (format "%d" (round (plist-get report :speed))) "–")
                                   :note "tokens a second, thinking included"))
               (:type stat :props (:label "A day" :value ,(horizon-usage-worth (plist-get report :a-day))
                                   :note ,(format "over the last seven; that is %s a month"
                                                  (horizon-usage-worth (* 30 (plist-get report :a-day))))))))
             ,@(when (> (length days) 1)
                 `((:type heading :props (:level 2 :text "By day"))
                   (:type chart :props (:title "Worth in dollars" :kind bar
                                        :labels ,(mapcar (lambda (day) (substring (car day) 5)) days)
                                        :series ((:name "worth" :values ,(mapcar (lambda (day) (plist-get (cdr day) :equivalent)) days)))))
                   (:type chart :props (:title "Tokens, in thousands" :kind bar
                                        :labels ,(mapcar (lambda (day) (substring (car day) 5)) days)
                                        :series ((:name "in" :values ,(mapcar (lambda (day) (/ (plist-get (cdr day) :input) 1000.0)) days))
                                                 (:name "out" :values ,(mapcar (lambda (day) (/ (plist-get (cdr day) :output) 1000.0)) days)))))))
             (:type heading :props (:level 2 :text "By what it was for"))
             ,@(when (> (length (plist-get report :by-purpose)) 1)
                 `((:type chart :props (:title "Worth in dollars" :kind bar
                                        :labels ,(mapcar (lambda (group) (format "%s" (car group))) (plist-get report :by-purpose))
                                        :series ((:name "worth" :values ,(mapcar (lambda (group) (plist-get (cdr group) :equivalent))
                                                                                 (plist-get report :by-purpose))))))))
             (:type table :props (:columns ,(cons "What" (cdr horizon-usage--columns))
                                  :rows ,(horizon-usage--rows (plist-get report :by-purpose) whole)))
             (:type heading :props (:level 2 :text "By model"))
             (:type table :props (:columns ,(cons "Model" (cdr horizon-usage--columns))
                                  :rows ,(horizon-usage--rows (plist-get report :by-model) whole)))
             (:type heading :props (:level 2 :text "By course"))
             ,(if (plist-get report :by-course)
                  `(:type stack :children
                    ((:type table :props (:columns ,(cons "Course" (cdr horizon-usage--columns))
                                          :rows ,(horizon-usage--rows (plist-get report :by-course) whole #'horizon-usage--course-title)))
                     (:type row :children
                      ,(cl-loop for (id) in (plist-get report :by-course)
                                when (ignore-errors (horizon-course id))
                                collect `(:type button
                                          :props (:label ,(horizon-usage--course-title id) :tone plain
                                                  :action (emit course-usage ,id)
                                                  :info "This course closely: lesson by lesson, and of what its requests were made"))))))
                '(:type text :props (:tone dim :text "No request of this time is known to be for a course. Requests are noted with their course since this view exists; the plan of a new course and its questions belong to none yet.")))
             (:type heading :props (:level 2 :text "Of what the requests were made"))
             ,@(if (zerop sent)
                   '((:type text :props (:tone dim :text "Not noted for the requests of this time: it is, since this view exists.")))
                 `((:type text
                    :props (:tone dim
                            :text ,(format "%s characters were sent, about %s tokens. What went in beyond that is what the agent adds by itself, and what the model read again from the cache."
                                           (horizon--tokens sent) (horizon--tokens (horizon-author-tokens sent)))))
                   (:type chart :props (:title "Characters sent, in thousands" :kind bar
                                        :labels ,(mapcar #'cadr horizon-usage--parts)
                                        :series ((:name "characters, in thousands"
                                                  :values ,(mapcar (lambda (part) (/ (or (plist-get parts (car part)) 0) 1000.0))
                                                                   horizon-usage--parts)))))
                   (:type table :props (:columns ("Part" "Characters" "About, in tokens" "Of all" "What it is")
                                        :rows ,(mapcar (lambda (part)
                                                         (let ((size (or (plist-get parts (car part)) 0)))
                                                           (list (nth 1 part) (horizon--tokens size)
                                                                 (horizon--tokens (horizon-author-tokens size))
                                                                 (horizon-views--share size sent) (nth 2 part))))
                                                       horizon-usage--parts)))))
             (:type heading :props (:level 2 :text "Where the time goes"))
             ,@(let* ((times (plist-get report :times))
                      (all (apply #'+ (mapcar (lambda (entry) (plist-get entry :seconds)) times)))
                      (before (apply #'+ (mapcar (lambda (entry) (* (plist-get entry :count) (or (plist-get entry :first) 0))) times))))
                 `((:type text
                    :props (:tone dim
                            :text ,(format "The model worked %s on what came back. About %s of that passed before its first word: it thinks, and nothing is seen. The rest it wrote; how long that takes goes by how much it writes. Thinks is the time to the first word of one request, Writes the time from then on, Answer what of the tokens was the answer itself, Beside it how many other requests were under way. Starting the agent for a request takes half a second of all that."
                                           (horizon--span all) (horizon-views--share before all))))
                   (:type table
                    :props (:columns ("What" "Requests" "Together" "One takes" "Thinks" "Writes" "Tokens out" "Answer" "Beside it")
                            :rows ,(mapcar (lambda (entry)
                                             (list (format "%s" (plist-get entry :purpose)) (plist-get entry :count)
                                                   (horizon--span (plist-get entry :seconds))
                                                   (horizon--span (plist-get entry :middle))
                                                   (if (plist-get entry :first) (horizon--span (plist-get entry :first)) "–")
                                                   (if (plist-get entry :writing) (horizon--span (plist-get entry :writing)) "–")
                                                   (horizon--tokens (plist-get entry :output))
                                                   (if (plist-get entry :written)
                                                       (format "%s chars" (horizon--tokens (plist-get entry :written)))
                                                     "–")
                                                   (if (plist-get entry :beside) (format "%.1f" (plist-get entry :beside)) "–")))
                                           times)))))
             (:type heading :props (:level 2 :text "The largest requests"))
             (:type table
              :props (:columns ("When" "What" "Model" "Took" "In" "Out" "Worth" "")
                      :rows ,(mapcar (lambda (event)
                                       (list (format-time-string "%d.%m. %H:%M" (plist-get event :time))
                                             (format "%s" (plist-get event :purpose))
                                             (horizon-model-label (plist-get event :model))
                                             (horizon--span (plist-get event :seconds))
                                             (horizon--tokens (plist-get event :input))
                                             (horizon--tokens (plist-get event :output))
                                             (horizon-usage-worth (plist-get event :equivalent))
                                             (concat (if (plist-get event :ok) "" "failed")
                                                     (if-let* ((course (plist-get event :course)))
                                                         (concat (if (plist-get event :ok) "" ", ") (horizon-usage--course-title course))
                                                       ""))))
                                     (plist-get report :largest))))))
       (:type heading :props (:level 2 :text "What is still to come"))
       ,@(if (null to-come)
             '((:type text :props (:tone dim :text "Every lesson of every course is composed: nothing more is asked unless you ask.")))
           `((:type text :props (:tone dim :text "The lessons not composed yet, by what a lesson took so far on this machine."))
             (:type table
              :props (:columns ("Course" "Lessons missing" "Worth, about" "Time of the model, about")
                      :rows ,(mapcar (lambda (entry)
                                       (list (plist-get entry :title) (plist-get entry :missing)
                                             (if (plist-get entry :worth) (horizon-usage-worth (plist-get entry :worth)) "not known yet")
                                             (if (plist-get entry :seconds) (horizon--span (plist-get entry :seconds)) "not known yet")))
                                     to-come)))))
       ,@(when-let* ((share (plist-get limit :utilization)) ((numberp share)))
           `((:type progress :props (:label ,(format "The subscription's limit (%s)" (or (plist-get limit :window) "now"))
                                     :value ,(round (* 100 share)) :max 100
                                     :info ,(format "%s" (or (plist-get limit :status) ""))))))
       (:type row :children
        ((:type button :props (:label "What is being made" :action (emit progress)
                               :info "The requests that wait, and those of this Emacs one by one"))
         (:type button :props (:label ,(format "The model: %s…" (horizon-model-label)) :action (emit select-model)))
         (:type button :props (:label "Settings" :action (emit settings)))))))))

;;;; One course, lesson by lesson

(defun horizon-usage--placed (events)
  "The requests among EVENTS, each with its lesson where that can be told.
A request says its lesson since lessons are noted.  One for a lesson from
before that is given the lesson composed in the same course within the
five seconds after it came back (in use that was a second at most); the
requests before it, while a lesson that had to be mended was being made,
are that lesson's too."
  (let (requests waiting)
    (dolist (event events)
      (pcase (plist-get event :what)
        ('request
         (push event requests)
         (when (and (null (plist-get event :lesson)) (plist-get event :course)
                    (equal (plist-get event :purpose) "a lesson"))
           (push event waiting)))
        ('composed
         (when (and (eq (plist-get event :kind) 'lesson) (plist-get event :lesson))
           (let* ((ago (lambda (request) (- (or (plist-get event :time) 0) (or (plist-get request :time) 0))))
                  (near (seq-filter (lambda (request)
                                      (and (equal (plist-get request :course) (plist-get event :course))
                                           (>= (funcall ago request) 0)))
                                    waiting))
                  ;; The one that brought the lesson: the last to come back before it.
                  (last (car (seq-filter (lambda (request) (<= (funcall ago request) 5)) near)))
                  (mended (and (plist-get event :repaired)
                               (seq-filter (lambda (request)
                                             (<= (funcall ago request) (+ 2 (or (plist-get event :seconds) 0))))
                                           near))))
             (dolist (request (delq nil (cons last mended)))
               ;; The events were read for this: they are no one else's.
               (plist-put request :lesson (plist-get event :lesson))
               (setq waiting (delq request waiting))))))))
    (nreverse requests)))

(defun horizon-usage--parts-sum (requests)
  "Of what REQUESTS were made, added up: a plist as of `horizon-author-footprint'."
  (let (sum)
    (dolist (request requests)
      (dolist (part horizon-usage--parts)
        (setq sum (plist-put sum (car part)
                             (+ (or (plist-get sum (car part)) 0)
                                (or (plist-get (plist-get request :parts) (car part)) 0))))))
    sum))

(defun horizon-usage--parts-size (parts)
  "The characters of PARTS, a plist as of `horizon-author-footprint', added up."
  (apply #'+ (mapcar (lambda (part) (or (plist-get parts (car part)) 0)) horizon-usage--parts)))

(defun horizon-usage-lesson-footprint (course lesson)
  "Of what the request for LESSON of COURSE would be made if it were sent now.
A plist as of `horizon-author-footprint'.  Nothing is sent."
  (horizon-author-footprint
   (horizon-author--lesson-prompt course lesson)
   (horizon-author--lesson-system horizon-author-lisp)
   (when-let* ((parts (delq nil (list (horizon-about-text) (horizon-notebook-text)))))
     (string-join parts "\n\n"))))

(defun horizon-usage-course-report (course events)
  "What the model took for COURSE, by what the log's EVENTS say: a plist.
:sum is all of it as of `horizon-author-usage'; :by-purpose a list of
\(NAME . USAGE); :parts of what the requests were made.  :lessons has a
plist for every lesson, in the course's order: :id :title :ready :steps,
:usage (all its requests), :made (those that composed it), :asked (those
to the tutor from within it) and :parts.  :unplaced is the usage of
requests for a lesson of which the log does not say which one.  :next is
the first lesson not composed yet with the :parts its request would have
now."
  (let* ((id (plist-get course :id))
         (requests (seq-filter (lambda (request) (equal (plist-get request :course) id))
                               (horizon-usage--placed events)))
         (usage (lambda (some) (horizon-author-usage (or some (list nil)))))
         (lessons (horizon-course-lessons course))
         (next (cl-find-if-not #'horizon-lesson-ready-p lessons)))
    (list :sum (funcall usage requests)
          :by-purpose (horizon-usage-groups requests :purpose)
          :parts (horizon-usage--parts-sum requests)
          :lessons
          (mapcar (lambda (lesson)
                    (let* ((own (seq-filter (lambda (request)
                                              (equal (plist-get request :lesson) (plist-get lesson :id)))
                                            requests))
                           (made (seq-filter (lambda (request) (equal (plist-get request :purpose) "a lesson"))
                                             own)))
                      (list :id (plist-get lesson :id) :title (plist-get lesson :title)
                            :ready (horizon-lesson-ready-p lesson)
                            :steps (length (plist-get lesson :steps))
                            :usage (funcall usage own) :made (funcall usage made)
                            :asked (funcall usage (seq-difference own made))
                            :parts (horizon-usage--parts-sum own))))
                  lessons)
          :unplaced (funcall usage (seq-filter (lambda (request)
                                                 (and (null (plist-get request :lesson))
                                                      (equal (plist-get request :purpose) "a lesson")))
                                               requests))
          :next (and next (list :id (plist-get next :id) :title (plist-get next :title)
                                :parts (ignore-errors (horizon-usage-lesson-footprint course next)))))))

(defun horizon-usage--parts-nodes (parts)
  "PARTS, a plist as of `horizon-author-footprint', as a chart and a table."
  (let ((sent (horizon-usage--parts-size parts)))
    `((:type chart :props (:title "Characters sent, in thousands" :kind bar
                           :labels ,(mapcar #'cadr horizon-usage--parts)
                           :series ((:name "characters, in thousands"
                                     :values ,(mapcar (lambda (part) (/ (or (plist-get parts (car part)) 0) 1000.0))
                                                      horizon-usage--parts)))))
      (:type table :props (:columns ("Part" "Characters" "About, in tokens" "Of all" "What it is")
                           :rows ,(mapcar (lambda (part)
                                            (let ((size (or (plist-get parts (car part)) 0)))
                                              (list (nth 1 part) (horizon--tokens size)
                                                    (horizon--tokens (horizon-author-tokens size))
                                                    (horizon-views--share size sent) (nth 2 part))))
                                          horizon-usage--parts))))))

(defvar horizon-usage--course nil
  "The id of the course `horizon-course-usage' showed last.")

;;;###autoload
(defun horizon-course-usage (&optional course)
  "Show what the model took for COURSE, lesson by lesson.
Tokens, time and worth of the whole course and of every lesson; what the
requests were for; of what they were made (instructions, what you said
about yourself, material, the words); and of what the request for the
next lesson would be made now.  Asked for by its key, the course is
chosen; drawn again, it is the one shown last."
  (interactive
   (list (let ((titles (mapcar (lambda (course) (cons (plist-get course :title) course))
                               (horizon-courses))))
           (cond ((null titles) (user-error "There is no course yet"))
                 ((null (cdr titles)) (cdar titles))
                 (t (cdr (assoc (completing-read "What it took, the course: " titles nil t)
                                titles)))))))
  (let* ((course (or course (and horizon-usage--course (horizon-course horizon-usage--course))
                     (car (horizon-courses))
                     (user-error "There is no course yet")))
         (report (horizon-usage-course-report course (horizon-log-events)))
         (sum (plist-get report :sum))
         (whole (plist-get sum :equivalent))
         (lessons (plist-get report :lessons))
         (unplaced (plist-get report :unplaced))
         (next (plist-get report :next))
         (parts (plist-get report :parts))
         (number 0))
    (setq horizon-usage--course (plist-get course :id))
    (horizon-views--show
     (format "What \"%s\" took" (plist-get course :title)) #'horizon-course-usage
     `((:type text
        :props (:tone dim
                :text "Every request sent for this course, with its tokens and its time. Worth is what it would have cost at the prices of the paid interface; the subscription pays. A composed lesson works without the model: only what you ask the tutor in it adds to this."))
       ,(horizon--usage-stats sum)
       ,@(if (zerop (plist-get sum :count))
             '((:type text :props (:tone dim :text "No request of the log is known to be for this course. Requests are noted with their course since the view of what the model took exists.")))
           `((:type heading :props (:level 2 :text "By what it was for"))
             (:type table :props (:columns ,(cons "What" (cdr horizon-usage--columns))
                                  :rows ,(horizon-usage--rows (plist-get report :by-purpose) whole)))
             (:type heading :props (:level 2 :text "Lesson by lesson"))
             ,@(when (cl-some (lambda (lesson) (> (plist-get (plist-get lesson :usage) :count) 0)) lessons)
                 `((:type chart
                    :props (:title "Tokens, in thousands" :kind bar
                            :labels ,(let ((n 0)) (mapcar (lambda (_) (format "%d" (cl-incf n))) lessons))
                            :series ((:name "in"
                                      :values ,(mapcar (lambda (lesson)
                                                         (/ (plist-get (plist-get lesson :usage) :input) 1000.0))
                                                       lessons))
                                     (:name "out"
                                      :values ,(mapcar (lambda (lesson)
                                                         (/ (plist-get (plist-get lesson :usage) :output) 1000.0))
                                                       lessons)))))))
             (:type table
              :props (:columns ("" "Lesson" "Requests" "In" "Out" "Took" "Worth" "Sent" "Tutor")
                      :rows
                      ,(append
                        (mapcar
                         (lambda (lesson)
                           (let* ((usage (plist-get lesson :usage))
                                  (none (zerop (plist-get usage :count))))
                             (list (cl-incf number)
                                   (concat (plist-get lesson :title)
                                           (cond ((not (plist-get lesson :ready)) " /(not composed yet)/")
                                                 (none " /(composed before this was noted)/")
                                                 (t "")))
                                   (if none "" (plist-get usage :count))
                                   (if none "" (horizon--tokens (plist-get usage :input)))
                                   (if none "" (horizon--tokens (plist-get usage :output)))
                                   (if none "" (horizon--span (plist-get usage :seconds)))
                                   (if none "" (horizon-usage-worth (plist-get usage :equivalent)))
                                   (if none ""
                                     (horizon--tokens (horizon-author-tokens
                                                       (horizon-usage--parts-size (plist-get lesson :parts)))))
                                   (let ((asked (plist-get (plist-get lesson :asked) :count)))
                                     (if (zerop asked) "" asked)))))
                         lessons)
                        (when (> (plist-get unplaced :count) 0)
                          (list (list "" "/Lessons, not known which/" (plist-get unplaced :count)
                                      (horizon--tokens (plist-get unplaced :input))
                                      (horizon--tokens (plist-get unplaced :output))
                                      (horizon--span (plist-get unplaced :seconds))
                                      (horizon-usage-worth (plist-get unplaced :equivalent))
                                      "" ""))))))
             (:type text
              :props (:tone dim
                      :text "In: the tokens the model read, with what the agent adds by itself and what came from the cache. Sent: what Horizon itself sent, in tokens, four characters to one. Tutor: the questions asked and the answers judged from within the lesson; they are among its requests. Not known which: requests for a lesson from before lessons were noted with them, after which no lesson was composed at once."))
             (:type heading :props (:level 2 :text "Of what the requests were made"))
             ,@(if (zerop (horizon-usage--parts-size parts))
                   '((:type text :props (:tone dim :text "Not noted for the requests of this course.")))
                 (horizon-usage--parts-nodes parts))))
       ,@(when next
           `((:type heading :props (:level 2 :text "The next lesson to compose"))
             ,@(if-let* ((would (plist-get next :parts)))
                   `((:type text
                      :props (:text ,(format "The request for \"%s\" would now be %s characters, about %s tokens, before the agent adds its own."
                                             (plist-get next :title)
                                             (horizon--tokens (horizon-usage--parts-size would))
                                             (horizon--tokens (horizon-author-tokens
                                                               (horizon-usage--parts-size would))))))
                     ,@(horizon-usage--parts-nodes would))
                 '((:type text :props (:tone dim :text "What its request would be made of could not be worked out."))))))
       ,@(when-let* ((entry (cl-find (plist-get course :id) (horizon-usage-to-come (horizon-log-events))
                                     :key (lambda (entry) (plist-get entry :course)) :test #'equal)))
           `((:type callout
              :props (:tone note :title "Still to come"
                      :text ,(format "%d lessons are not composed yet. By what a lesson took so far on this machine: %s, and %s of the model's time."
                                     (plist-get entry :missing)
                                     (if (plist-get entry :worth) (concat "about " (horizon-usage-worth (plist-get entry :worth)))
                                       "worth not known yet")
                                     (if (plist-get entry :seconds) (concat "about " (horizon--span (plist-get entry :seconds)))
                                       "a time not known yet"))))))
       (:type row :children
        ((:type button :props (:label "Every course" :action (emit usage)
                               :info "What the model took for all of Horizon, in depth"))
         (:type button :props (:label "Made with" :action (emit footprint ,(plist-get course :id))
                               :info "With what this course and each lesson were made: the model, how hard it thought, when, and word for word what was sent"))
         (:type button :props (:label "Another course…" :action (emit course-usage)
                               :info "The same for another of your courses"))
         (:type button :props (:label "Open the file" :action (emit file ,(plist-get course :id))
                               :info "The course is an Org file you can read and change"))))))))

(provide 'horizon-usage)
;;; horizon-usage.el ends here
