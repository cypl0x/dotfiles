;;; horizon-views.el --- Overviews: concepts, time, numbers, parts, settings  -*- lexical-binding: t; -*-

;;; Commentary:

;; What the home view leads to, each made of the same parts as lessons:
;;
;; - the map of concepts: what is learned, what is due, what can come
;;   next, and what the model suggests beyond the courses there are;
;; - the timeline: what was done, day by day;
;; - the analytics: how learning goes, and how well the model composes
;;   (whether lessons were valid at once, how much they differ);
;; - the gallery: every part there is, live, to try out;
;; - the settings.
;;
;; All of them are read from the learner's state, the log and the course
;; files, so they work without a model.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui)
(require 'horizon-ui-view)
(require 'horizon-ui-parts)
(require 'horizon-ui-figure)
(require 'horizon-ui-web)
(require 'horizon-ui-exercise)
(require 'horizon-learner)
(require 'horizon-course)
(require 'horizon-session)
(require 'horizon-author)
(require 'horizon-tutor)
(require 'horizon-shelf)
(require 'horizon-prompt)

(declare-function horizon "horizon")
(declare-function horizon--show "horizon")
(declare-function horizon-apply-prefs "horizon")
(declare-function horizon-new-course "horizon")
(declare-function horizon-import-course "horizon")
(declare-function horizon-restore-course "horizon")
(declare-function horizon-info "horizon-manual")
(declare-function horizon-open-lesson "horizon")
(declare-function horizon-want "horizon")
(declare-function horizon-ask-menu "horizon-ask")
(defvar horizon-home-buffer)
(defvar horizon--home-shown)
(defvar horizon--overview)

(defvar horizon-views--current nil "The function that draws the overview shown.")

(defun horizon-views--bar ()
  (list (list "q" "back" #'horizon "back to the home view")
        (list "g r" "again" #'horizon-views-refresh "read everything again")))

(declare-function horizon-report-nodes "horizon-report")
(declare-function horizon-matches "horizon-match")
(declare-function horizon-report-emit "horizon-report")

(defun horizon-views-refresh ()
  "Read and draw the overview shown again."
  (interactive)
  (when horizon-views--current (funcall horizon-views--current)))

(defconst horizon-views--states
  '((learned good "learned") (due warning "due for review") (next note "can come next") (later plain "later"))
  "A concept's state, its tone and its words.")

(defvar horizon-views--map-hidden nil
  "The states whose concepts the map leaves out, until Emacs ends.")

(defvar horizon-usage-span)
(defvar horizon-places)
(declare-function horizon-usage "horizon-usage")
(declare-function horizon-course-usage "horizon-usage")
(declare-function horizon-footprint "horizon-footprint")
(declare-function horizon-footprint-emit "horizon-footprint")
(declare-function horizon-versions-emit "horizon-versions")
(declare-function horizon-place-heading "horizon")

(defun horizon-views--emit (name &rest arguments)
  (pcase name
    ('home (horizon))
    ('note (call-interactively #'horizon-remember) (horizon-notebook))
    ('note-file (find-file-other-window (horizon-notebook-file)))
    ('note-itself (horizon-set-pref :notes-by-itself (if (horizon-notebook-by-itself-p) 'off 'on)) (horizon-notebook))
    ('note-forget (horizon-notebook-forget (nth (car arguments) (reverse (horizon-notebook-notes)))) (horizon-notebook))
    ('note-again (horizon-notebook-again (nth (car arguments) (reverse (horizon-notebook-forgotten)))) (horizon-notebook))
    ('restore (horizon-restore-course (nth (car arguments) (horizon-removed-courses))) (horizon-removed))
    ('forget (let ((one (nth (car arguments) (horizon-removed-courses))))
               (when (yes-or-no-p (format "Delete \"%s\" for good? " (plist-get one :title)))
                 (horizon-course-forget one))
               (horizon-removed)))
    ('lesson (horizon-open-lesson (horizon-course (nth 0 arguments)) (nth 1 arguments)))
    ('new (horizon-new-course (car arguments)))
    ('want (horizon-want (car arguments)) (message "Noted for later: %s" (car arguments)))
    ('suggest (horizon-views-suggest))
    ('matches (horizon-matches))
    ('map-state (let ((state (car arguments)))
                  (setq horizon-views--map-hidden
                        (if (memq state horizon-views--map-hidden)
                            (delq state horizon-views--map-hidden)
                          (cons state horizon-views--map-hidden)))
                  (horizon-map)))
    ('map-only (setq horizon-views--map-hidden
                     (remq (car arguments) (mapcar #'car horizon-views--states)))
               (horizon-map))
    ('map-all (setq horizon-views--map-hidden nil) (horizon-map))
    ('pref (horizon-set-pref (nth 0 arguments) (nth 1 arguments)) (horizon-save)
           (horizon-apply-prefs) (horizon-views-refresh))
    ('select-model (call-interactively #'horizon-select-model))
    ('settings (horizon-settings))
    ('progress (horizon-progress))
    ('manual (horizon-info))
    ('open-directory (let ((directory (car arguments)))
                       (if (file-directory-p directory) (dired-other-window directory)
                         (message "Nothing is there yet: %s" (abbreviate-file-name directory)))))
    ('usage (require 'horizon-usage) (horizon-usage))
    ('usage-span (require 'horizon-usage) (setq horizon-usage-span (car arguments)) (horizon-usage))
    ('versions (require 'horizon-versions) (apply #'horizon-versions-emit arguments))
    ('course-usage (require 'horizon-usage)
                   (if (car arguments) (horizon-course-usage (horizon-course (car arguments)))
                     (call-interactively #'horizon-course-usage)))
    ('file (find-file-other-window (horizon-course-file (horizon-course (car arguments)))))
    ('compose (horizon-compose-all (horizon-course (car arguments))) (horizon-progress))
    ('compose-stop (horizon-author-stop (horizon-course (car arguments))) (horizon-progress))
    ('about (horizon-about-set (car arguments)))
    ('about-introduce (call-interactively #'horizon-introduce-yourself))
    ('about-forget (when (y-or-n-p "Forget what you said about yourself? ")
                     (horizon-set-pref :about nil) (horizon-views-refresh)))
    ('tutor (let ((words (read-string "How should the tutor be? (empty: as it is) "
                                      (horizon-pref :tutor))))
              (horizon-set-pref :tutor (unless (string-blank-p words) words))
              (horizon-save) (horizon-views-refresh)))
    ('shelf-add (call-interactively #'horizon-shelf-add))
    ('shelf-update (horizon-shelf-update) (horizon-views-refresh))
    ('shelf-put (call-interactively #'horizon-shelf-put) (horizon-views-refresh))
    ('take (horizon-import-course (car arguments)) (horizon))
    ('mascot-make (call-interactively #'horizon-mascot-make))
    ('mascot-customize (let ((horizon-mascot-customize-worn t)) (call-interactively #'horizon-mascot-customize)))
    ('mascot-customize-other (call-interactively #'horizon-mascot-customize))
    ('mascot-customize-one (let ((one (nth (car arguments) (horizon-mascot-kept))))
                          (horizon-mascot-customize
                           (horizon-prompt-read (format "Customize %s (what should be different): "
                                                        (plist-get one :name)))
                           one)))
    ('mascot-earlier (call-interactively #'horizon-mascot-back) (horizon-views-refresh))
    ('mascot-back (horizon-mascot-back (nth (car arguments) (horizon-mascot-kept))) (horizon-views-refresh))
    ('mascot-wear-library (horizon-mascot-wear-library (car arguments)) (horizon-views-refresh))
    ('mascot-customize-library
     (let ((one (cl-find (car arguments) (horizon-mascot-library)
                         :key (lambda (one) (plist-get one :name)) :test #'equal)))
       (horizon-mascot-customize
        (horizon-prompt-read (format "Customize %s (what should be different): " (plist-get one :name)))
        one)))
    ('mascot-reset (horizon-mascot-reset) (horizon-views-refresh))
    ('tip (apply #'horizon-tips-emit arguments))
    ('insight (apply #'horizon-insight-emit arguments))
    ('report (require 'horizon-report) (apply #'horizon-report-emit arguments))
    ('footprint (require 'horizon-footprint)
                (if (memq (car arguments) '(text would choose directory))
                    (apply #'horizon-footprint-emit arguments)
                  (horizon-footprint (horizon-course (car arguments)) (cadr arguments))))
    ('new-tutor (call-interactively #'horizon-new-tutor))
    ('choose-tutor (call-interactively #'horizon-choose-tutor) (horizon-views-refresh))
    ('open-tutor (call-interactively #'horizon-open-tutor))
    ('wishes (let ((words (read-string "How should every lesson be for you? (empty: no wish) "
                                       (horizon-pref :wishes))))
               (horizon-set-pref :wishes (unless (string-blank-p words) words))
               (horizon-save) (horizon-views-refresh)))))

(defun horizon-views--show (title draw children)
  "Show the overview TITLE made of CHILDREN; DRAW draws it again."
  (let ((new (not (and (eq horizon-views--current draw)
                       (when-let* ((buffer (get-buffer horizon-home-buffer)))
                         (not (buffer-local-value 'horizon--home-shown buffer)))))))
  (setq horizon-views--current draw)
  (horizon--show
   `(:type stack :props (:gap 1)
     :children (,(horizon-place-heading draw title)
                ;; A tip about what this view shows, where tips have a
                ;; name for the view.
                ,@(when-let* ((where (horizon-tips--view-name draw))
                              (tip (horizon-tips-node where)))
                    (list tip))
                ,@children))
   (list :emit #'horizon-views--emit :bar #'horizon-views--bar
         :menu #'horizon-ask-menu)
   ;; Another overview starts at its top; the same one drawn again stays.
   (not new))
  (with-current-buffer horizon-home-buffer (setq-local horizon--home-shown nil horizon--overview draw))))

;;;; The map of concepts

(defun horizon-views-concepts ()
  "Every concept of every course, each a plist.
:id :name :summary :needs :course :lessons (that teach it) :state, which
is `learned', `due', `next' (what it builds on is there) or `later'."
  (let ((known (horizon-concepts)) all)
    (dolist (course (horizon-courses))
      (dolist (concept (plist-get course :concepts))
        (let* ((id (plist-get concept :id))
               (lessons (cl-remove-if-not (lambda (lesson) (member id (plist-get lesson :concepts)))
                                          (horizon-course-lessons course)))
               (memory (cdr (assoc id known)))
               (met (cl-some (lambda (lesson) (horizon-lesson-done-p course lesson)) lessons)))
          (unless (cl-find id all :key (lambda (c) (plist-get c :id)) :test #'equal)
            (push (list :id id :name (or (plist-get concept :name) id)
                        :summary (plist-get concept :summary) :needs (plist-get concept :needs)
                        :course course :lessons lessons :memory memory
                        :state (cond ((and memory (> (plist-get memory :due) 0)) 'due)
                                     ((or memory met) 'learned)))
                  all)))))
    (setq all (nreverse all))
    ;; What is not met yet comes next when all it builds on is there.
    (dolist (concept all)
      (unless (plist-get concept :state)
        (plist-put concept :state
                   (if (cl-every (lambda (need)
                                   (let ((other (cl-find need all :key (lambda (c) (plist-get c :id))
                                                         :test #'equal)))
                                     (or (null other) (memq (plist-get other :state) '(learned due)))))
                                 (plist-get concept :needs))
                       'next 'later))))
    all))

(defun horizon-views--state-badge (state concepts)
  "The key to the map for STATE, an entry of `horizon-views--states'.
It says how many of CONCEPTS are so; a click takes them off the map and
puts them back, and the map follows the mouse on it."
  (let* ((name (car state))
         (mine (cl-remove-if-not (lambda (c) (eq (plist-get c :state) name)) concepts))
         (off (and (memq name horizon-views--map-hidden) t))
         (names (mapconcat (lambda (c) (plist-get c :name)) (cl-subseq mine 0 (min 6 (length mine))) ", ")))
    `(:type badge :id ,(format "state-%s" name)
      :props (:tone ,(nth 1 state) :off ,off
              :text ,(format "%s: %d" (nth 2 state) (length mine))
              :action (emit map-state ,name)
              :info ,(cond ((null mine) "no concept is so")
                           (off (format "not on the map now: %s%s" names (if (> (length mine) 6) ", …" "")))
                           (t (format "%s%s" names (if (> (length mine) 6) ", …" ""))))
              :menu (("Show only these" . (emit map-only ,name))
                     ("Show all" . (emit map-all)))))))

(defun horizon-views--concept-card (concept all)
  "The details of CONCEPT, shown while it is the one chosen on the map of ALL."
  (let* ((id (plist-get concept :id)) (course (plist-get concept :course))
         (memory (plist-get concept :memory)) (state (plist-get concept :state))
         ;; One filled button: the first lesson on it that is still to do.
         (open (cl-find-if-not (lambda (lesson) (horizon-lesson-done-p course lesson))
                               (plist-get concept :lessons))))
    `(:type card :id ,(concat "about-" id)
      :props (:when (:expr (= (state "map") ,id)) :title ,(plist-get concept :name)
              :tone ,(nth 1 (assq state horizon-views--states)))
      :children
      ((:type text :props (:text ,(or (plist-get concept :summary) "No words about it yet.")))
       (:type text
        :props (:tone dim
                :text ,(concat
                        (let ((words (nth 2 (assq state horizon-views--states))))
                          (concat (upcase (substring words 0 1)) (substring words 1)))
                        (if memory
                            (format " · %d exercises remembered, %d due%s"
                                    (plist-get memory :memories) (plist-get memory :due)
                                    (if-let* ((s (plist-get memory :stability)))
                                        (if (< s 1.5) ", holds about a day"
                                          (format ", holds about %d days" (round s)))
                                      ""))
                          "")
                        (if-let* ((needs (plist-get concept :needs)))
                            (format " · builds on %s"
                                    (mapconcat
                                     (lambda (need)
                                       (or (plist-get (cl-find need all :key (lambda (c) (plist-get c :id))
                                                               :test #'equal)
                                                      :name)
                                           need))
                                     needs ", "))
                          "")
                        (format " · from \"%s\"" (plist-get course :title)))))
       (:type row
        :children
        ,(mapcar (lambda (lesson)
                   `(:type button
                     :props (:label ,(concat (if (horizon-lesson-done-p course lesson) "✓ " "▸ ")
                                             (plist-get lesson :title))
                             :tone ,(if (and (eq lesson open) (memq state '(next due))) 'good 'plain)
                             :action (emit lesson ,(plist-get course :id) ,(plist-get lesson :id))
                             :info ,(or (plist-get lesson :objective) "Open this lesson"))))
                 (plist-get concept :lessons)))))))

(defun horizon-views-suggest ()
  "Ask the model what could be learned beyond the courses there are."
  (interactive)
  (let ((concepts (horizon-views-concepts)))
    (message "Horizon: asking what could come next…")
    (horizon-author-ask
     (concat "What the learner has courses on:\n"
             (mapconcat (lambda (course)
                          (format "- %s (%s)" (plist-get course :title) (or (plist-get course :topic) "")))
                        (horizon-courses) "\n")
             "\n\nTheir concepts and how far they are:\n"
             (mapconcat (lambda (concept)
                          (format "- %s: %s" (plist-get concept :name) (plist-get concept :state)))
                        concepts "\n"))
     (concat "You advise one learner in Horizon, a learning environment, on what to learn next. From what they learn already, suggest six topics for new courses: two broader (the field around it), two narrower (one thing in depth), two related (a neighbouring field that uses the same ideas). Each is a topic one could ask a course for, in a few words, with one sentence on why it fits this learner now.\n\nJSON: {\"suggestions\": [{\"topic\": \"…\", \"kind\": \"broader, narrower or related\", \"why\": \"…\"}]}\n\n"
             horizon-author--json-only)
     (lambda (json why)
       (if (null json) (message "Horizon: no suggestions came (%s)" why)
         (horizon-set-pref
          :suggested
          (delq nil (mapcar (lambda (entry)
                              (when-let* ((topic (horizon-author--get entry 'topic)))
                                (list :topic (format "%s" topic)
                                      :kind (format "%s" (or (horizon-author--get entry 'kind) "related"))
                                      :why (format "%s" (or (horizon-author--get entry 'why) "")))))
                            (horizon-author--get json 'suggestions))))
         (horizon-save)
         (when (eq horizon-views--current #'horizon-map) (horizon-map))
         (message "Horizon: suggestions are on the map"))))))

;;;###autoload
(defun horizon-map ()
  "Show the concepts of all courses: learned, due, next, and what lies beyond."
  (interactive)
  (let* ((every (horizon-views-concepts))
         ;; What the key to the map has switched off is left out.
         (concepts (cl-remove-if (lambda (c) (memq (plist-get c :state) horizon-views--map-hidden)) every))
         (first (or (cl-find 'due concepts :key (lambda (c) (plist-get c :state)))
                    (cl-find 'next concepts :key (lambda (c) (plist-get c :state)))
                    (car concepts)))
         (suggested (horizon-pref :suggested)))
    (horizon-views--show
     "Map of concepts" #'horizon-map
     (append
      (cond
       ((null every)
        '((:type callout :props (:tone tip :title "No concepts yet"
                                 :text "A course brings its concepts along. Make one from the home view."))))
       ((null concepts)
        `((:type row
           :children ,(mapcar (lambda (state) (horizon-views--state-badge state every))
                              horizon-views--states))
          (:type callout :props (:tone note :title "Nothing on the map"
                                 :text "Every kind of concept is switched off. A click on one of them above brings its concepts back."))
          (:type button :props (:label "Show all" :tone good :action (emit map-all)))))
       (t
        `((:type row
           :children ,(mapcar (lambda (state) (horizon-views--state-badge state every))
                              horizon-views--states))
          ;; Each choice of what is on it is a map of its own: it is laid
          ;; out for what it shows and seen whole, not where the other was.
          (:type graph
           :id ,(concat "map" (mapconcat (lambda (state)
                                           (if (memq (car state) horizon-views--map-hidden)
                                               (format "-%s" (car state))
                                             ""))
                                         horizon-views--states ""))
           :props (:layout web :value ,(plist-get first :id)
                   :spotlight ,(mapcar (lambda (state)
                                         (list :part (format "state-%s" (car state))
                                               :nodes (cl-loop for c in concepts
                                                               when (eq (plist-get c :state) (car state))
                                                               collect (plist-get c :id))))
                                       horizon-views--states)
                   :nodes ,(mapcar (lambda (concept)
                                     (list :id (plist-get concept :id) :label (plist-get concept :name)
                                           :group (plist-get (plist-get concept :course) :title)
                                           :tone (nth 1 (assq (plist-get concept :state) horizon-views--states))
                                           :info (format "%s. %s" (nth 2 (assq (plist-get concept :state)
                                                                               horizon-views--states))
                                                         (or (plist-get concept :summary) ""))))
                                   concepts)
                   :edges ,(cl-loop for concept in concepts
                                    append (cl-loop for need in (plist-get concept :needs)
                                                    when (cl-find need concepts :key (lambda (c) (plist-get c :id))
                                                                  :test #'equal)
                                                    collect (list :from need :to (plist-get concept :id))))))
          ,@(mapcar (lambda (concept) (horizon-views--concept-card concept every)) concepts))))
      `((:type heading :props (:level 2 :text "Beyond what you learn now"))
        ,@(if suggested
              (mapcar (lambda (entry)
                        `(:type card :props (:title ,(format "%s · %s" (plist-get entry :topic) (plist-get entry :kind)))
                          :children
                          ((:type text :props (:text ,(plist-get entry :why)))
                           (:type row :children
                            ((:type button :props (:label "Make a course" :tone good
                                                   :action (emit new ,(plist-get entry :topic))))
                             (:type button :props (:label "Later" :action (emit want ,(plist-get entry :topic))
                                                   :info "Keep it on the home view as something wanted")))))))
                      suggested)
            '((:type text :props (:tone dim :text "Nothing suggested yet."))))
        (:type row
         :children
         ((:type button :props (:label ,(if suggested "Suggest anew" "Suggest what to learn next")
                                :action (emit suggest)
                                :info "The model looks at your courses and names broader, narrower and related topics"))
          (:type button :props (:label "Matches: one card at a time" :tone plain :action (emit matches)
                                :info "An agent looks around at what you learn and work with, and brings courses that could suit you")))))))))

;;;; The timeline

(defun horizon-views--by-day (events)
  "EVENTS grouped by day: an alist of day to events, newest day first."
  (let (days)
    (dolist (event events)
      (push event (alist-get (horizon-day (plist-get event :time)) days nil nil #'equal)))
    (sort days (lambda (a b) (string> (car a) (car b))))))

(defun horizon-views--title (course-id lesson-id)
  (or (when-let* ((course (and course-id (horizon-course course-id)))
                  (lesson (horizon-course-lesson course lesson-id)))
        (plist-get lesson :title))
      lesson-id "?"))

;;;###autoload
(defun horizon-timeline ()
  "Show what was done, day by day."
  (interactive)
  (let* ((events (horizon-log-events))
         (days (horizon-views--by-day events))
         (last (cl-loop with day = (horizon-day) repeat 14
                        collect day do (setq day (horizon--day-before day)))))
    (horizon-views--show
     "Timeline" #'horizon-timeline
     (if (null events)
         '((:type callout :props (:tone tip :title "Nothing yet" :text "What you do in lessons and reviews appears here.")))
       `((:type chart
          :props (:title "Answers a day, the last two weeks" :kind bar
                  :labels ,(mapcar (lambda (day) (substring day 8)) (reverse last))
                  :series ((:name "answers"
                            :values ,(mapcar (lambda (day)
                                               (cl-count 'answer (cdr (assoc day days))
                                                         :key (lambda (e) (plist-get e :what))))
                                             (reverse last))))))
         (:type timeline
          :props (:events
                  ,(cl-loop
                    for (day . entries) in (seq-take days 30)
                    append
                    (delq nil
                          (mapcar
                           (lambda (event)
                             (pcase (plist-get event :what)
                               ('lesson
                                (list :when day
                                      :label (format "Lesson: %s" (horizon-views--title (plist-get event :course)
                                                                                         (plist-get event :lesson)))
                                      :info (format "%s of %s right at the first try, %d min"
                                                    (plist-get event :right) (plist-get event :exercises)
                                                    (round (/ (or (plist-get event :seconds) 0) 60.0)))))
                               ('review
                                (list :when day :label (format "Review of %s exercises" (plist-get event :exercises))
                                      :info (format "%s right at the first try" (plist-get event :right))))
                               ('composed
                                (when (eq (plist-get event :kind) 'outline)
                                  (list :when day :label (format "Course made: %s" (plist-get event :course))
                                        :info (format "%s lessons planned" (plist-get event :lessons)))))))
                           (reverse entries))))))
         (:type text :props (:tone dim :text ,(format "%s with something done, %d answers in all."
                                                    (if (= (length days) 1) "One day"
                                                      (format "%d days" (length days)))
                                                    (cl-count 'answer events :key (lambda (e) (plist-get e :what)))))))))))

;;;; The analytics

(defun horizon-views--share (part whole)
  (if (and whole (> whole 0)) (format "%d %%" (round (* 100.0 (/ (float part) whole)))) "–"))

(defun horizon-views--rows (events key &optional names)
  "First answers among EVENTS counted by KEY: rows of name, count, share right.
NAMES is an alist of what KEY holds to the words shown for it."
  (let (table)
    (dolist (event events)
      (when (and (eq (plist-get event :what) 'answer) (plist-get event :first) (plist-get event key))
        (let ((cell (or (assoc (plist-get event key) table)
                        (car (push (list (plist-get event key) 0 0) table)))))
          (cl-incf (nth 1 cell))
          (when (>= (or (plist-get event :credit) 0) 1) (cl-incf (nth 2 cell))))))
    (mapcar (lambda (cell) (list (format "%s" (or (cdr (assoc (nth 0 cell) names)) (nth 0 cell)))
                                 (nth 1 cell)
                                 (horizon-views--share (nth 2 cell) (nth 1 cell))))
            (sort table (lambda (a b) (> (nth 1 a) (nth 1 b)))))))

;;;###autoload
(defun horizon-analytics ()
  "Show how learning goes, and how well lessons were composed."
  (interactive)
  (let* ((events (horizon-log-events))
         (firsts (cl-remove-if-not (lambda (e) (and (eq (plist-get e :what) 'answer) (plist-get e :first))) events))
         (right (cl-count-if (lambda (e) (>= (or (plist-get e :credit) 0) 1)) firsts))
         (sessions (cl-remove-if-not (lambda (e) (memq (plist-get e :what) '(lesson review))) events))
         (seconds (apply #'+ (mapcar (lambda (e) (or (plist-get e :seconds) 0)) sessions)))
         (composed (cl-remove-if-not (lambda (e) (and (eq (plist-get e :what) 'composed)
                                                      (eq (plist-get e :kind) 'lesson)))
                                     events))
         (asked (cl-remove-if-not (lambda (e) (eq (plist-get e :what) 'asked)) events))
         (liked (let (rows)
                  (maphash (lambda (_key entry)
                             (push (list (pcase (plist-get entry :liked) (0 "more like this") (1 "fine") (_ "not my way"))
                                         (or (plist-get entry :scheme) ""))
                                   rows))
                           (or (plist-get (horizon-state) :schemes) (make-hash-table)))
                  rows)))
    (horizon-views--show
     "Analytics" #'horizon-analytics
     `((:type row
        :children
        ((:type stat :props (:label "Right at the first try" :value ,(horizon-views--share right (length firsts))
                             :note ,(format "%d of %d answers" right (length firsts))))
         (:type stat :props (:label "Time in lessons" :value ,(format "%d min" (round (/ seconds 60.0)))
                             :note ,(if (= (length sessions) 1) "one lesson or review"
                                      (format "%d lessons and reviews" (length sessions)))))
         (:type stat :props (:label "Remembered" :value ,(hash-table-count (plist-get (horizon-state) :memories))
                             :note ,(format "%d due now" (length (horizon-memories-due)))))))
       ;; What the model makes of the numbers stands before the tables one looks things up in.
       ,@(progn (require 'horizon-report) (horizon-report-nodes))
       ,@(unless (eq horizon-gamification 'off)
           `((:type heading :props (:level 2 :text "Badges"))
             (:type table :props (:columns ("Badge" "What for" "Where you are")
                                  :rows ,(mapcar (lambda (badge)
                                                   (list (plist-get badge :name) (plist-get badge :words)
                                                         (if (plist-get badge :earned) "reached"
                                                           (format "%d of %d" (plist-get badge :have)
                                                                   (plist-get badge :need)))))
                                                 (horizon-badges))))))
       (:type heading :props (:level 2 :text "By kind of exercise"))
       ,(if firsts `(:type table :props (:columns ("Exercise" "Answers" "Right at first")
                                        :rows ,(horizon-views--rows events :part)))
          '(:type text :props (:tone dim :text "No answers yet.")))
       (:type heading :props (:level 2 :text "By concept"))
       ,(if firsts `(:type table :props (:columns ("Concept" "Answers" "Right at first")
                                        :rows ,(horizon-views--rows
                                                events :concept
                                                (mapcar (lambda (c) (cons (plist-get c :id) (plist-get c :name)))
                                                        (horizon-views-concepts)))))
          '(:type text :props (:tone dim :text "No answers yet.")))
       (:type heading :props (:level 2 :text "How the model composed"))
       ,@(if (null composed)
             '((:type text :props (:tone dim :text "No lesson was composed on this machine yet.")))
           `((:type row
              :children
              ((:type stat :props (:label "Valid at the first answer"
                                   :value ,(horizon-views--share
                                            (cl-count-if (lambda (e) (eql 0 (plist-get e :problems-first))) composed)
                                            (length composed))
                                   :note ,(format "%d lessons" (length composed))))
               (:type stat :props (:label "Valid after one repair"
                                   :value ,(horizon-views--share
                                            (cl-count-if (lambda (e) (eql 0 (plist-get e :problems))) composed)
                                            (length composed))))
               (:type stat :props (:label "Used Emacs Lisp"
                                   :value ,(cl-count-if (lambda (e) (plist-get e :used-lisp)) composed)))))
             (:type table
              :props (:columns ("Lesson" "Steps" "Faults at first" "After repair" "Unlike the others" "Seconds")
                      :rows ,(mapcar (lambda (e)
                                       (list (format "%s" (plist-get e :lesson)) (plist-get e :steps)
                                             (plist-get e :problems-first) (plist-get e :problems)
                                             (if (numberp (plist-get e :variety))
                                                 (format "%.2f" (plist-get e :variety)) "–")
                                             (plist-get e :seconds)))
                                     (last composed 20))))
             (:type text :props (:tone dim :text "Unlike the others: 1 means no step has the shape of a step in an earlier lesson of the course, 0 means all do."))))
       (:type heading :props (:level 2 :text "What you said about lessons"))
       ,(if liked `(:type table :props (:columns ("You said" "The shape of the lesson") :rows ,liked))
          '(:type text :props (:tone dim :text "Nothing said yet; the question comes at the end of a lesson.")))
       (:type heading :props (:level 2 :text "Questions to the tutor"))
       ,(if asked
            `(:type table
              :props (:columns ("Kind" "How often")
                      :rows ,(let (table)
                               (dolist (e asked) (cl-incf (alist-get (plist-get e :kind) table 0)))
                               (mapcar (lambda (cell) (list (format "%s" (car cell)) (cdr cell)))
                                       (sort table (lambda (a b) (> (cdr a) (cdr b))))))))
          '(:type text :props (:tone dim :text "None yet. Press a on anything in a lesson.")))))))

;;;; The gallery of parts

(defconst horizon-views--examples
  '((stack :type stack :props (:gap 0)
           :children ((:type text :props (:text "One thing.")) (:type text :props (:text "Under it, another."))))
    (row :type row
         :children ((:type badge :props (:text "left")) (:type badge :props (:text "middle" :tone good))
                    (:type badge :props (:text "right" :tone warning))))
    (columns :type columns :props (:weights (1 2))
             :children ((:type text :props (:text "A narrow column."))
                        (:type text :props (:text "A column twice as wide, for what needs the room: the longer text, the picture."))))
    (card :type card :props (:title "Worth knowing" :tone tip)
          :children ((:type text :props (:text "A card sets apart what belongs together."))))
    (fold :type fold :props (:label "Why is that so?")
          :children ((:type text :props (:text "Because the detail is here for who wants it, and out of the way for who does not."))))
    (divider :type divider :props (:label "then"))
    (heading :type heading :props (:text "A smaller heading" :level 2))
    (text :type text :props (:text "Running text with *bold*, /italic/ and `code`.\n\n- a list\n- of two"))
    (callout :type callout :props (:tone warning :title "Careful" :text "The last index is the length less one."))
    (code :type code :props (:language "python" :title "halve.py" :text "def halve(n):\n    return n // 2"))
    (quote :type quote :props (:text "Premature optimization is the root of all evil." :by "Donald Knuth"))
    (keys :type keys :props (:keys "C-x C-s" :does "save the file"))
    (badge :type badge :props (:text "new" :tone good))
    (terms :type terms
           :props (:items ((:term "buffer" :meaning "The text Emacs holds in memory.")
                           (:term "window" :meaning "A view onto a buffer."))))
    (steps :type steps :props (:items ("Read the question." "Predict the answer." "Check it.") :more "Next step"))
    (choice :type choice :id "way" :props (:label "Which way?" :options ("left" "right" "straight on") :value 0))
    (checks :type checks :props (:label "What do you know already?" :options ("loops" "functions" "recursion")))
    (toggle :type toggle :props (:label "Show the solution" :value nil))
    (field :type field :props (:label "Your name for it" :placeholder "type here"))
    (link :type link :props (:text "The Emacs manual" :target "https://www.gnu.org/software/emacs/manual/"))
    (flow :type flow
          :props (:steps ((:label "read" :info "Text becomes a form.") (:label "eval" :info "The form becomes a value.")
                          (:label "print" :info "The value becomes text again."))))
    (timeline :type timeline
              :props (:events ((:when "1958" :label "Lisp" :info "John McCarthy describes it.")
                               (:when "1976" :label "Emacs" :info "A set of macros for the editor TECO.")
                               (:when "1985" :label "GNU Emacs" :info "The first public release."))))
    (heat :type heat
          :props (:title "Answers by day and hour" :columns ("morning" "noon" "evening") :rows ("Mon" "Tue" "Wed")
                  :values ((2 0 5) (1 3 0) (0 4 6))))
    (progress :type progress :props (:label "Lessons done" :value 3 :max 8))
    (activity :type activity :props (:label "Making a lesson" :usual 120
                                     :info "While something is made: it moves, and says how long such a thing takes"))
    (stat :type stat :props (:label "Right at the first try" :value "80 %" :note "8 of 10"))
    (type :type type
          :props (:prompt "Which function gives the first element of a list in Emacs Lisp?" :accept ("car") :code t
                  :hints ("Three letters.") :near ((:text "first" :why "That is the newer name from cl-lib; the old one has three letters."))
                  :explain "`car` gives the first element, `cdr` the rest."))
    (number :type number
            :props (:prompt "How many comparisons does binary search need at most for 1000 sorted entries?"
                    :answer 10 :within 0 :hints ("How often can 1000 be halved?") :explain "2 to the 10th is 1024."))
    (order :type order
           :props (:prompt "Put the steps in order." :items ("read" "eval" "print") :explain "Read, eval, print: the loop of a Lisp."))
    (match :type match
           :props (:prompt "What belongs together?"
                   :pairs ((:left "car" :right "the first element") (:left "cdr" :right "the rest")
                           (:left "cons" :right "puts both together"))))
    (sort :type sort
          :props (:prompt "Which of these change the buffer?" :groups ("changes it" "leaves it")
                  :items ((:text "insert" :group 0) (:text "point" :group 1) (:text "delete-region" :group 0)
                          (:text "buffer-string" :group 1))))
    (recall :type recall
            :props (:prompt "What is a closure? Say it to yourself, then look."
                    :answer "A function together with the variables it saw where it was made."))
    (press :type press :props (:prompt "Press the keys that save a file in Emacs." :keys ("C-x" "C-s")))
    (task :type task
          :props (:prompt "Make the second word the first, with as few keys as you can."
                  :start "▮world hello" :goal "hello world" :mode "text"
                  :hints ("Emacs has a command that swaps two words.")))
    (drawing :type drawing
             :props (:text "A ball that bounces" :width 160 :height 90 :every 0.4
                     :frames ("<circle cx='80' cy='25' r='12' fill='#51afef'/><line x1='20' y1='80' x2='140' y2='80' stroke='#888'/>"
                              "<circle cx='80' cy='50' r='12' fill='#51afef'/><line x1='20' y1='80' x2='140' y2='80' stroke='#888'/>"
                              "<ellipse cx='80' cy='70' rx='14' ry='10' fill='#51afef'/><line x1='20' y1='80' x2='140' y2='80' stroke='#888'/>"
                              "<circle cx='80' cy='50' r='12' fill='#51afef'/><line x1='20' y1='80' x2='140' y2='80' stroke='#888'/>")))
    (write :type write
           :props (:prompt "Why does a bed in the shade need less water than one in the sun?"
                   :answer "In the shade less water leaves the soil and the leaves, because both stay cooler; so the same watering lasts longer."
                   :points ("Less water evaporates from cool soil."
                            "The plants themselves lose less through their leaves."))))
  "Examples for the gallery, for the parts whose description has none.
The examples in the descriptions are also sent to the model; these are not.")

(defun horizon-views--part (entry)
  "The gallery's fold for the part ENTRY, a cons of its name and what it is."
  (let* ((name (car entry)) (plist (cdr entry))
         (doc (string-join (split-string (or (plist-get plist :doc) "") "[ \t\n]+" t) " "))
         (example (copy-tree (or (plist-get plist :example) (cdr (assq name horizon-views--examples))))))
    ;; Ids of its own, so that two examples do not share what they hold.
    (when example
      (horizon-ui-walk example
                       (lambda (node)
                         (when (stringp (plist-get node :id))
                           (plist-put node :id (format "%s-%s" name (plist-get node :id)))))))
    `(:type fold :id ,(format "gallery-%s" name)
      ;; The line says what it is in a few words; all of it is inside.
      :props (:label ,(format "%s: %s" name
                              (truncate-string-to-width
                               (or (car (split-string doc "\\. \\|: \\|\\.\\'" t)) "") 60 nil nil "…")))
      :children ((:type text :props (:tone dim :text ,doc))
                 ,@(and example (list example))))))

;;;###autoload
(defun horizon-gallery ()
  "Show every part lessons are composed from, live, to try out."
  (interactive)
  (horizon-views--show
   "Parts" #'horizon-gallery
   (cons
    `(:type text
      :props (:tone dim
              :text ,(format "%d parts. Lessons, answers of the tutor and these overviews are all composed from them. Everything here can be used: click, move, answer."
                             (length horizon-ui-parts))))
    (cl-loop
     for group in '(layout text input action figure exercise)
     for parts = (cl-remove-if-not (lambda (entry) (eq (plist-get (cdr entry) :group) group))
                                   (reverse horizon-ui-parts))
     when parts
     append (list `(:type heading :props (:level 2 :text ,(capitalize (symbol-name group))))
                  `(:type stack :props (:gap 0) :children ,(mapcar #'horizon-views--part parts)))))))

;;;; What is being made

(defvar horizon--in-place)
(defvar familiar-agent-rate-limit)
(declare-function horizon-indicator-count "horizon-indicator" (number))
(declare-function horizon-compose-all "horizon" (course))

(defvar horizon--progress-timer nil "The timer that keeps the view of what is being made up to date.")

(defun horizon--span (seconds)
  "SECONDS as one says it: 41 s, 3 min, 2 h 10 min."
  (cond ((null seconds) "")
        ((< seconds 90) (format "%d s" (round seconds)))
        ((< seconds 5400) (format "%d min" (round seconds 60)))
        (t (format "%d h %d min" (floor seconds 3600) (round (mod seconds 3600) 60)))))

(defun horizon--tokens (number) (if number (horizon-indicator-count number) ""))

(defun horizon--usage-stats (usage)
  "USAGE, a plist of `horizon-author-usage', as stats in a row."
  `(:type row :children
    ((:type stat :props (:label "Requests" :value ,(plist-get usage :count)
                         :note ,(cond ((> (plist-get usage :failed) 0) (format "%d failed" (plist-get usage :failed)))
                                      ((> (plist-get usage :flying) 0) (format "%d wait" (plist-get usage :flying)))
                                      (t "all came back"))))
     (:type stat :props (:label "Tokens in" :value ,(horizon--tokens (plist-get usage :input))
                         :note ,(format "%s of them from the cache" (horizon--tokens (plist-get usage :cached)))))
     (:type stat :props (:label "Tokens out" :value ,(horizon--tokens (plist-get usage :output))
                         :note "what the model wrote"))
     (:type stat :props (:label "Time of the model" :value ,(horizon--span (plist-get usage :seconds))
                         :note "added up; several run at once"))
     (:type stat :props (:label "Worth" :value ,(format "$%.2f" (plist-get usage :equivalent))
                         :note "at the paid interface's prices; the subscription pays")))))

(defun horizon--progress-refresh (&rest _)
  "Draw the view of what is being made again, if it is in sight; else rest."
  (let ((buffer (get-buffer horizon-home-buffer)))
    (if (and buffer (eq (buffer-local-value 'horizon--overview buffer) #'horizon-progress)
             (get-buffer-window buffer t))
        (unless (minibufferp (window-buffer (selected-window)))
          (let ((horizon--in-place t)) (with-current-buffer buffer (horizon-progress))))
      (when horizon--progress-timer
        (cancel-timer horizon--progress-timer)
        (setq horizon--progress-timer nil)))))

;;;###autoload
(defun horizon-progress ()
  "Show what Horizon is making, and what the model was asked.
How far every course is composed; each request that waits, since when and
of which model; those that came back in this Emacs with their time and
their tokens; and the sum since the beginning.  It keeps itself up to date
while it is in sight."
  (interactive)
  (let* ((flying (reverse (seq-filter (lambda (request) (eq (plist-get request :state) 'flying)) horizon-author--requests)))
         (ended (seq-remove (lambda (request) (eq (plist-get request :state) 'flying)) horizon-author--requests))
         (ever (horizon-author-usage
                (or (seq-filter (lambda (event) (eq (plist-get event :what) 'request)) (horizon-log-events))
                    ;; None yet: an empty sum, not that of this Emacs.
                    (list nil))))
         (courses (seq-filter (lambda (course)
                                (let ((outlook (horizon-author-outlook course)))
                                  (or (< (plist-get outlook :ready) (plist-get outlook :all)) (plist-get outlook :failed))))
                              (horizon-courses)))
         (limit (bound-and-true-p familiar-agent-rate-limit)))
    (horizon-views--show
     "What is being made" #'horizon-progress
     `((:type text
        :props (:tone dim
                :text ,(format "Everything Horizon has the model do beside your work. The model is %s%s; it is asked through the agent, on the subscription."
                               (horizon-model-label)
                               (if horizon-effort (format ", thinking %s" horizon-effort) ""))))
       (:type text :props (:text ,(pcase (length flying)
                                    ;; Not all of it is the model's: a PDF is set here.
                                    (0 "*Nothing is being made right now*")
                                    (1 "*One thing is being made right now*")
                                    (n (format "*%d things are being made at once*" n)))))
       ;; Each moves by itself: the time, how far by what such a thing took
       ;; before, and what the model has written so far.
       ,@(mapcar (lambda (request)
                   `(:type activity
                     :props (:label ,(plist-get request :what) :since ,(plist-get request :started)
                             ,@(when-let* ((usual (horizon-author-usual (plist-get request :what)))) (list :usual usual))
                             :tell ,(lambda () (horizon-author-telling request))
                             :info ,(format "%s characters were sent to %s" (horizon--tokens (plist-get request :sent))
                                            (horizon-author-by request)))))
                 flying)
       (:type text :props (:text "*Courses that are not whole yet*"))
       ,@(if (null courses)
             '((:type text :props (:tone dim :text "Every lesson of every course is composed: all of them work without the model.")))
           (mapcar
            (lambda (course)
              (let* ((outlook (horizon-author-outlook course)) (id (plist-get course :id))
                     (title (lambda (lesson-id) (or (plist-get (horizon-course-lesson course lesson-id) :title) lesson-id))))
                `(:type card :id ,(concat "progress-" id) :props (:title ,(plist-get course :title))
                  :children
                  ((:type progress :props (:label ,(format "%d of %d lessons composed" (plist-get outlook :ready) (plist-get outlook :all))
                                           :value ,(plist-get outlook :ready) :max ,(max 1 (plist-get outlook :all))))
                   (:type text
                    :props (:tone dim
                            :text ,(string-join
                                    (delq nil
                                          (list (cond ((plist-get outlook :making)
                                                       (format "Under way: %s." (mapconcat title (plist-get outlook :making) ", ")))
                                                      (t "None under way."))
                                                (and (plist-get outlook :whole) (plist-get outlook :seconds)
                                                     (format "The rest takes about %s." (horizon--span (plist-get outlook :seconds))))
                                                (and (plist-get outlook :each)
                                                     (format "A lesson took %s so far." (horizon--span (plist-get outlook :each))))
                                                (and (not (plist-get outlook :whole)) (not (plist-get outlook :making))
                                                     "The missing ones are composed when you get to them, or all at once.")))
                                    " ")))
                   ,@(mapcar (lambda (entry)
                               `(:type text :props (:tone bad :text ,(format "Could not be made: %s (%s)" (funcall title (car entry)) (cdr entry)))))
                             (plist-get outlook :failed))
                   (:type row :children
                    (,@(if (plist-get outlook :whole)
                           `((:type button :props (:label "Stop after the lessons under way" :action (emit compose-stop ,id)
                                                   :info "What is there stays; the rest can be composed later")))
                         `((:type button :props (:label "Compose the rest now" :tone good :action (emit compose ,id)))))
                     (:type button :props (:label "Open the file" :action (emit file ,id)))))))))
            courses))
       (:type text :props (:text "*In this Emacs*"))
       ,(horizon--usage-stats (horizon-author-usage (or horizon-author--requests (list nil))))
       ,@(when ended
           `((:type table
              :props (:columns ("What" "Model" "Took" "First word" "In" "Out" "Cached" "")
                      :rows ,(mapcar (lambda (request)
                                       (list (plist-get request :what) (horizon-author-by request)
                                             (horizon--span (plist-get request :seconds))
                                             (if-let* ((first (plist-get request :first-token))) (horizon--span first) "")
                                             (horizon--tokens (plist-get request :input))
                                             (horizon--tokens (plist-get request :output))
                                             (horizon--tokens (plist-get request :cached))
                                             (if (eq (plist-get request :state) 'failed)
                                                 (format "failed: %s" (truncate-string-to-width (or (plist-get request :why) "") 40 nil nil "…"))
                                               "")))
                                     (seq-take ended 25))))))
       (:type text :props (:text "*Since the beginning*"))
       ,(horizon--usage-stats ever)
       ,@(when-let* ((share (plist-get limit :utilization)) ((numberp share)))
           `((:type progress :props (:label ,(format "The subscription's limit (%s)" (or (plist-get limit :window) "now"))
                                     :value ,(round (* 100 share)) :max 100
                                     :info ,(format "%s" (or (plist-get limit :status) ""))))))
       (:type row :children
        ((:type button :props (:label "What it all took, in depth" :action (emit usage)
                               :info "By day, by what it was for, by model and by course; of what the requests were made; what is still to come"))
         (:type button :props (:label ,(format "The model: %s…" (horizon-model-label)) :action (emit select-model)))
         (:type button :props (:label "Settings" :action (emit settings))))))))
  ;; A request that comes back is shown at once, the seconds every few.
  (add-hook 'horizon-author-request-functions #'horizon--progress-refresh)
  (unless (or horizon--progress-timer noninteractive)
    (setq horizon--progress-timer (run-with-timer 5 5 #'horizon--progress-refresh))))

;;;; What is remembered about the learner

;;;###autoload
(defun horizon-remember (words)
  "Note WORDS about yourself; they go with every request from now on."
  (interactive (list (read-string "Remember about you: ")))
  (if (horizon-notebook-add words)
      (message "Noted. It goes with every request from now on.")
    (message "That was noted already, or nothing was said."))
  (when (eq horizon-views--current #'horizon-notebook) (horizon-notebook)))

;;;###autoload
(defun horizon-notebook ()
  "Show what Horizon remembers about you, to add to, correct and forget."
  (interactive)
  (let ((notes (reverse (horizon-notebook-notes)))
        (forgotten (reverse (horizon-notebook-forgotten))))
    (horizon-views--show
     "What Horizon remembers" #'horizon-notebook
     `((:type text
        :props (:tone dim
                :text "Notes about you that last: what you know, how you like to learn, where you stumble. They go with every request, so that a lesson made next month knows what was found out today. You write them, and the model does when it learns something worth keeping."))
       (:type row :children
        ((:type button :props (:label "Note something" :tone good :action (emit note)
                               :info "A sentence about you, in your words"))
         (:type button :props (:label "Open the file" :action (emit note-file)
                               :info "An Org file: change, add and remove lines by hand"))
         (:type button
          :props (:label ,(if (horizon-notebook-by-itself-p) "The model notes things by itself: yes"
                            "The model notes things by itself: no")
                  :tone plain :action (emit note-itself)
                  :info "Whether the model may add a note when it learns something about you that lasts. You see each one when it is made, and can forget it here"))))
       ,@(if (null notes)
             '((:type callout :props (:tone note :title "Nothing yet"
                                      :text "Nothing was noted so far.")))
           (cl-loop for note in notes for n from 0
                    collect
                    ;; A card of its own, so that the words have the whole
                    ;; width: beside a button they would get a column.
                    `(:type card
                      :props (:title ,(string-trim (substring note 0 (- (length note)
                                                                        (length (horizon-notebook-words note))))))
                      :children
                      ((:type text :props (:text ,(horizon-notebook-words note)))
                       (:type button :props (:label "Forget" :tone plain :action (emit note-forget ,n)
                                             :info "It goes with no request any more; it stays under Forgotten"))))))
       ,@(when forgotten
           `((:type fold :id "horizon-forgotten" :props (:label ,(format "Forgotten (%d)" (length forgotten)))
              :children
              ,(cl-loop for note in forgotten for n from 0
                        collect
                        `(:type row :children
                          ((:type button :props (:label "Remember again" :tone plain :action (emit note-again ,n)))
                           (:type text :props (:tone dim :text ,(horizon-notebook-words note)))))))))))))

;;;; Removed courses

;;;###autoload
(defun horizon-removed ()
  "Show the courses that were removed: bring one back, or delete it for good."
  (interactive)
  (let ((removed (horizon-removed-courses)))
    (horizon-views--show
     "Removed courses" #'horizon-removed
     (if (null removed)
         '((:type callout :props (:tone note :title "Nothing was removed"
                                  :text "A course you remove lies here until you bring it back or delete it for good.")))
       (cons
        '(:type text :props (:tone dim :text "Nothing of these is lost: every lesson is kept, and what you did in a course is there again when it comes back."))
        (cl-loop
         for one in removed for n from 0
         collect
         `(:type card
           :props (:title ,(plist-get one :title))
           :children
           ((:type text
             :props (:tone dim
                     :text ,(format "%d lessons · removed %s · %s"
                                    (plist-get one :lessons)
                                    (format-time-string "%F %R" (plist-get one :time))
                                    (if (plist-get one :file) "kept as a file"
                                      "only in strata's record now"))))
            (:type row :children
             ((:type button :props (:label "Bring back" :tone good :action (emit restore ,n)
                                    :info "It is among your courses again, with what you did in it"))
              ,@(when (plist-get one :file)
                  `((:type button :props (:label "Delete for good" :tone plain :action (emit forget ,n)
                                          :info "The file is deleted. What strata recorded of it stays in its record"))))))))))))))

;;;; Horizon itself

;;;###autoload
(defun horizon-itself ()
  "Show what Horizon is, what there is of it here, and where it lies."
  (interactive)
  (let* ((courses (horizon-courses))
         (lessons (apply #'+ (mapcar (lambda (course) (length (horizon-course-lessons course))) courses)))
         (ready (apply #'+ (mapcar (lambda (course) (cl-count-if #'horizon-lesson-ready-p (horizon-course-lessons course)))
                                   courses)))
         (count (lambda (directory)
                  (if (file-directory-p directory) (length (directory-files directory nil "\\`[^.]")) 0)))
         (lies `(("Courses" ,horizon-directory "one Org file each; yours to read, change and give away")
                 ("What you learned" ,horizon-state-directory "what you remember and when it is due, your settings, and the log")
                 ("Something to read" ,(bound-and-true-p horizon-material-directory) "what was written for you")
                 ("Tutors" ,(bound-and-true-p horizon-tutor-directory) "the tutors you made")
                 ("Shelves" ,(bound-and-true-p horizon-shelf-directory) "courses others made")))
         (lies (seq-filter #'cadr lies)))
    (horizon-views--show
     "Horizon itself" #'horizon-itself
     `((:type icon :props (:name "horizon" :size 96 :moving always :text "The sun coming up over the horizon"))
       (:type text
        :props (:text "Horizon is a place to learn anything, inside Emacs. You say in your own words what you want to learn; the model asks what it must know about you, plans a course and composes every lesson for you from parts: text, figures you can touch, exercises of many kinds. What is composed is a file of yours and works without the model and without a network; the model is asked again only when you ask it something, or for a lesson that is not composed yet. What you learned comes back for review when it is about to fade."))
       (:type row :children
        ((:type stat :props (:label "Courses" :value ,(length courses)
                             :note ,(format "%d of %d lessons composed" ready lessons)))
         (:type stat :props (:label "Remembered" :value ,(hash-table-count (plist-get (horizon-state) :memories))
                             :note ,(format "%d due now" (length (horizon-memories-due)))))
         (:type stat :props (:label "Something to read"
                             :value ,(funcall count (or (bound-and-true-p horizon-material-directory) ""))
                             :note "written for you"))
         (:type stat :props (:label "The model" :value ,(horizon-model-label)
                             :note "asked through the agent, on the subscription"))))
       (:type button :props (:label "The manual" :action (emit manual)
                             :info "Everything about Horizon, to read in Info: keys, views, every part"))
       (:type heading :props (:level 2 :text "Everything there is"))
       ,@(mapcar (lambda (place)
                   `(:type icon
                     :props (:name ,(nth 1 place) :size 26 :action ,(car place)
                             :label ,(format "%s: %s%s" (nth 2 place) (nth 3 place)
                                             (if-let* ((key (car (where-is-internal (car place)))))
                                                 (format "   (%s)" (key-description key))
                                               "")))))
                 horizon-places)
       (:type heading :props (:level 2 :text "Where it lies"))
       (:type table :props (:columns ("What" "Where" "What is in it")
                            :rows ,(mapcar (lambda (entry) (list (nth 0 entry) (abbreviate-file-name (nth 1 entry)) (nth 2 entry)))
                                           lies)))
       (:type row :children
        ,(mapcar (lambda (entry)
                   (let ((directory (nth 1 entry)))
                     `(:type button
                       :props (:label ,(format "Open: %s" (nth 0 entry))
                               :action (emit open-directory ,directory)
                               :info ,(abbreviate-file-name directory)))))
                 lies))))))

;;;; The settings

(defconst horizon--about-system
  (concat "A learner introduces themselves to a learning environment. Sort what they say into these fields, in their own words, shortened to a phrase each: name; languages (which they speak, and in which they want lessons, if said); profession (what they do); interests; knows (schooling, fields they are at home in); age; location; more (anything else a teacher should take into account). Only what they say in this message: leave a field out when it says nothing on it, guess nothing, add nothing. What is known about them from before may stand below; it is kept already, so do not repeat it in a field, and note nothing of this message a second time.

JSON: {\"name\": \"…\", \"languages\": \"…\", \"profession\": \"…\", \"interests\": \"…\", \"knows\": \"…\", \"age\": \"…\", \"location\": \"…\", \"more\": \"…\"}

"
          horizon-author--json-only)
  "What the model is told when it sorts an introduction into the fields.")

(defun horizon--about-refresh ()
  "Show again whichever of the home view and the settings is there."
  (if horizon-views--current (horizon-views-refresh)
    ;; Called from anywhere, perhaps before Horizon was ever shown.
    (when (and (boundp 'horizon-home-buffer) (get-buffer horizon-home-buffer)) (horizon))))

;;;###autoload
(defun horizon-introduce-yourself (words)
  "Tell Horizon who you are, in WORDS of your own; all of it is optional.
What you say is kept at once, and the model sorts it into the fields of the
settings (name, languages, what you do, interests …), where each can be
changed and removed.  It goes with every request from then on, so that
examples, language and tone fit you.  It is in your state file only."
  (interactive
   (list (horizon-prompt-read "Introduce yourself (what you do and like, your languages; empty: not now): ")))
  (if (string-blank-p words) (message "Nothing said; the fields are in the settings")
    (let ((before (horizon-about :more)))
      ;; Kept first, whole: sorting it needs the model, having it does not.
      (horizon-set-about :more (string-join (delq nil (list before (string-trim words))) " "))
      (horizon-set-pref :about-asked t)
      (horizon--about-refresh)
      (condition-case err
          (progn
            (horizon-author-ask
             (concat "The learner writes:\n" (string-trim words)) horizon--about-system
             (lambda (json why)
               (if (null json) (message "Kept as you wrote it (%s)" (or why "it could not be sorted"))
                 (horizon-set-about :more before)
                 (pcase-dolist (`(,key . ,_) horizon-about-fields)
                   (when-let* ((value (horizon-author--get json (intern (substring (symbol-name key) 1))))
                               ((stringp value)) ((not (string-blank-p value))))
                     (horizon-set-about key (if (and (eq key :more) before) (concat before " " value) value))))
                 ;; Nothing it could place: the words stay as they were written.
                 (unless (horizon-about) (horizon-set-about :more (string-trim words)))
                 (horizon--about-refresh)
                 (message "Noted. What Horizon knows about you is in the settings"))))
            (message "Kept. Sorting it into the fields…"))
        (error (message "Kept as you wrote it (%s)" (error-message-string err)))))))

(defun horizon-about-set (key)
  "Ask for what the learner says on KEY and remember it; empty forgets it."
  (pcase-let ((`(,_ ,label ,what) (assq key horizon-about-fields)))
    (horizon-set-about key (read-string (format "%s (%s; empty: nothing): " label what) (horizon-about key)))
    (horizon-set-pref :about-asked t)
    (horizon--about-refresh)))

(defun horizon--choose (prompt choices now)
  "Read one of CHOICES, each (NAME LABEL WORDS), with PROMPT; NOW is marked.
Returns the name; what is typed and not among them, as a symbol."
  (let* ((table (mapcar (lambda (choice) (cons (nth 1 choice) choice)) choices))
         (completion-extra-properties
          (list :annotation-function
                (lambda (label)
                  (when-let* ((choice (cdr (assoc label table))))
                    (concat (propertize (format "  %s" (nth 2 choice)) 'face 'completions-annotations)
                            (and (equal (car choice) now) (propertize "  (now)" 'face 'success)))))))
         (answer (completing-read prompt (lambda (string predicate action)
                                           (if (eq action 'metadata) '(metadata (display-sort-function . identity))
                                             (complete-with-action action table string predicate)))
                                  nil nil nil nil (nth 1 (assoc now choices)))))
    (cond ((assoc answer table) (car (cdr (assoc answer table))))
          ((string-blank-p answer) now)
          (t (intern (string-trim answer))))))

;;;###autoload
(defun horizon-select-model (model)
  "Choose MODEL, which everything in Horizon is made and answered with.
One of `horizon-models', or any name the agent takes, typed.  It is
remembered.  What is being composed right now goes on with the old one."
  (interactive
   (list (horizon--choose "Horizon asks the model: "
                          (cons (list nil "Opus, the newest"
                                      "Strong, composes well; goes on to a new version by itself")
                                horizon-models)
                          (horizon-pref :model horizon-model))))
  (horizon-set-pref :model model)
  (horizon-apply-prefs)
  (horizon-views-refresh)
  (message "Horizon asks %s from now on" (horizon-model-label)))

;;;###autoload
(defun horizon-select-effort (effort)
  "Choose EFFORT, how hard the model thinks for Horizon; it is remembered."
  (interactive (list (horizon--choose "The model thinks: " horizon-efforts (horizon-pref :effort horizon-effort))))
  (unless (assq effort horizon-efforts) (user-error "There is no effort %s" effort))
  (horizon-set-pref :effort effort)
  (horizon-apply-prefs)
  (horizon-views-refresh)
  (message "The model thinks %s for Horizon" (downcase (nth 1 (assq effort horizon-efforts)))))

;;;###autoload
(defun horizon-settings ()
  "Show what can be set, and set it."
  (interactive)
  (cl-flet ((options (label key now choices)
              `((:type text :props (:text ,(format "*%s*" label)))
                (:type row
                 :children ,(mapcar (lambda (choice)
                                      `(:type button
                                        :props (:label ,(nth 1 choice)
                                                :tone ,(if (equal now (car choice)) 'good 'plain)
                                                :action (emit pref ,key ,(car choice))
                                                :info ,(nth 2 choice))))
                                    choices)))))
    (horizon-views--show
     "Settings" #'horizon-settings
     `(,@(options "How much of a game" :gamification (horizon-pref :gamification horizon-gamification)
                  '((off "Nothing" "Nothing is counted for show")
                    (minimal "Points and a level" "Shown quietly on the home view and at the end of a lesson")
                    (full "All of it" "Points, level, what was reached, and the days in a row unless you say otherwise below")))
       ,@(options "Days in a row" :streaks (horizon-pref :streaks)
                  '((nil "With the game" "Shown when all of the game is, not otherwise")
                    (on "Shown" "Counted at home and spoken of, however much of a game the rest is")
                    (off "Not shown" "Nowhere: not at home, not among the points, not by the mascot, and no badge is given for them")))
       ,@(options "Icons" :icons-moving (horizon-pref :icons-moving)
                  '((nil "Move under the mouse" "An icon moves while the mouse or the keyboard is on it")
                    (always "Always move" "Every icon moves all the time: the sun at home keeps coming up")
                    (never "Stand still" "No icon moves, wherever it is")))
       ,@(options "Tips" :tips (horizon-pref :tips)
                  '((nil "Everywhere" "A tip on the home view, on the overviews and while something is made. An agent makes them from where you are, what you have in front of you and what you have not used yet; it is asked only while you are in Horizon")
                    (waits "Only while waiting" "A tip while a course or a lesson is being made, none at home or on an overview")
                    (off "None" "No tips, and nothing is asked of the model for them")))
       ,@(options "Insights" :insights (horizon-pref :insights)
                  '((nil "Shown" "On the home view, beside the level: one number about your learning at a time, a statistic, a rule of thumb or a forecast. Horizon reckons some itself; the agent that makes the tips finds others in the same numbers")
                    (off "None" "No number there, and nothing is asked of the model for one")))
       (:type button :props (:label "Every insight that was shown, and the numbers" :tone plain :action (emit insight timeline)
                             :info "What was shown, what you did with it, what can be said now, and every number behind it"))
       (:type button :props (:label "Every tip that was shown" :tone plain :action (emit tip timeline)
                             :info "When, where and why each was shown, how long it stayed and what you did with it; also what waits"))
       ,@(options "A mascot on the home view" :mascot (horizon-pref :mascot)
                  '((nil "None" "No figure")
                    (t "Moving" "A small figure that moves a little and says what there is to do")
                    (still "Still" "The figure, without movement")))
       ,@(options "How the mascot gets from one frame to the next" :mascot-smooth (horizon-pref :mascot-smooth)
                  `((static "It jumps" "Frame after frame, as it was drawn")
                    (2 "A little" "Two frames between two drawn ones")
                    (nil "Smoothly" "Its parts turn and shift evenly and what comes or goes fades; Horizon reckons the frames between, nothing more is drawn")
                    (average "Smoother" ,(format "%d frames between two drawn ones" (cdr (assq 'average horizon-mascot-smooth-levels))))
                    (max "As smoothly as it goes" ,(format "%d frames between two drawn ones; more costs more than it shows" horizon-mascot-smooth-most))))
       (:type row :children
        ((:type button :props (:label "Have a mascot of your own drawn" :action (emit mascot-make)
                               :info "Say what it is and how it looks; it is drawn for you in three moods"))
         ,@(when (horizon-pref :mascot-own)
             '((:type button :props (:label "Customize it, in your words" :action (emit mascot-customize)
                                     :info "Say what should be different; the one you have is kept"))
               (:type button :props (:label "The sun again" :action (emit mascot-reset)))))
         (:type button :props (:label "Choose among all…" :action (emit mascot-earlier)
                               :info "Those that come with Horizon and every mascot that was ever drawn for you, also earlier states and removed ones from strata's record; each is shown while you choose"))))
       ,@(when-let* ((library (horizon-mascot-library)))
           `((:type fold :id "horizon-mascots-library"
              :props (:label ,(format "Mascots that come with Horizon (%d)" (length library)))
              :children
              ((:type text :props (:tone dim :text "Drawn already: a click on a name wears one at once, without the model. The right click customizes one in your words, like one of your own."))
               ;; Three in a picture, side by side, each with its name (a
               ;; wider picture is cut off); under it a button for each, in
               ;; the same order.
               ,@(cl-loop
                  for four in (seq-partition library 3)
                  append
                  (let ((side (lambda (mood)
                                (let ((count (apply #'max (mapcar (lambda (one) (length (plist-get (plist-get one :moods) mood)))
                                                                  four))))
                                  (cl-loop for n below count
                                           collect
                                           (let ((at -140))
                                             (mapconcat
                                              (lambda (one)
                                                (let ((frames (plist-get (plist-get one :moods) mood)))
                                                  (format "<g transform='translate(%d 0)'>%s<text x='70' y='122' text-anchor='middle' font-size='11' fill='#8a8a8a'>%s</text></g>"
                                                          (cl-incf at 140) (nth (mod n (length frames)) frames)
                                                          (horizon-ui--escape (plist-get one :name)))))
                                              four "")))))))
                    `((:type drawing
                       :props (:frames ,(funcall side 'glad) :hover ,(funcall side 'waiting)
                               :text ,(format "Mascots: %s" (mapconcat (lambda (one) (plist-get one :name)) four ", "))
                               :width 420 :height 126 :every 0.7
                               :info "As they are when you did something today; under the mouse, as they wait for you"))
                      (:type row :children
                       ,(mapcar
                         (lambda (one)
                           (let ((worn (equal (plist-get one :moods) (plist-get (horizon-pref :mascot-own) :moods)))
                                 (name (plist-get one :name)))
                             `(:type button
                               :props (:label ,name ,@(if worn '(:tone good) '(:tone plain))
                                       :action (emit mascot-wear-library ,name)
                                       :menu (("Customize…" . (emit mascot-customize-library ,name)))
                                       ;; (The echo area says the label first.)
                                       :info ,(format "%s%s. The right click customizes it in your words; what comes of that is yours, this one stays"
                                                      (plist-get one :wish) (if worn " (the one you have)" ""))))))
                         four)))))))))
       ,@(when-let* ((kept (horizon-mascot-kept)))
           `((:type fold :id "horizon-mascots"
              :props (:label ,(format "Every mascot that was drawn (%d)" (length kept)))
              :children
              ,(cl-loop
                for one in kept for n from 0
                collect
                `(:type row :children
                  ((:type drawing
                    :props (:frames ,(plist-get (plist-get one :moods) 'glad)
                            :text ,(or (plist-get one :name) "A mascot") :width 140 :height 110))
                   (:type stack :children
                    ((:type text :props (:text ,(format "*%s*%s" (plist-get one :name)
                                                        (if (equal (plist-get one :kept)
                                                                   (plist-get (horizon-pref :mascot-own) :kept))
                                                            "  /the one you have/" ""))))
                     (:type text
                      :props (:tone dim
                              :text ,(concat (format-time-string "%F %R" (plist-get one :kept))
                                             (if (plist-get one :wish) (concat " · " (plist-get one :wish)) "")
                                             (if (plist-get one :from)
                                                 (format " · changed from %s" (plist-get one :from)) ""))))
                     (:type row :children
                      (,@(unless (equal (plist-get one :kept) (plist-get (horizon-pref :mascot-own) :kept))
                           `((:type button :props (:label "Wear again" :tone plain :action (emit mascot-back ,n)))))
                       (:type button :props (:label "Customize" :tone plain :action (emit mascot-customize-one ,n)
                                             :info "Say what should be different about this one; what comes of it is worn, this one stays"))))))))))))
       ,@(options "Energy" :energy (horizon-pref :energy)
                  '((nil "Not counted" "Lessons can always be started")
                    (t "Counted" "Five to begin with; a miss at the first try costs one, one comes back every half hour and by every review; at none, new lessons wait")))
       ,@(options "Hints that come by themselves" :hint-delays (horizon-pref :hint-delays horizon-hint-delays)
                  '((nil "Only when asked" "H shows a hint; none appears by itself")
                    ((45 100) "After 45 s and 100 s" "The first hint after 45 seconds without an answer, the next after 100")
                    ((20 50) "After 20 s and 50 s" "Sooner")))
       ,@(options "Pictures" :frontend (horizon-pref :frontend horizon-ui-frontend)
                  '((auto "As the frame can" "Pictures in a graphical frame, text in a terminal")
                    (graphical "Pictures" "Charts and graphs as pictures")
                    (terminal "Text only" "Everything as text, as in a terminal")))
       ,@(options "Emacs Lisp in lessons" :lisp (horizon-pref :lisp horizon-author-lisp)
                  '((t "Allowed" "The model may write Emacs Lisp where the parts do not reach")
                    (nil "Parts only" "Lessons are composed from the parts and expressions only")))
       (:type text :props (:text "*About you*"))
       (:type text :props (:tone dim :text "Optional, each of it. What stands here is told to the model with every request, so that examples, language and tone fit you. It is kept in your state file, nowhere else."))
       (:type row :children
        ,(mapcar (pcase-lambda (`(,key ,label ,what))
                   `(:type button
                     :props (:label ,(if-let* ((value (horizon-about key)))
                                         (format "%s: %s" label (truncate-string-to-width value 36 nil nil "…"))
                                       (format "%s…" label))
                             :tone ,(if (horizon-about key) 'good 'plain)
                             :action (emit about ,key)
                             :info ,(if (horizon-about key) (format "%s  Change it, or empty it" (horizon-about key))
                                      what))))
                 horizon-about-fields))
       (:type row :children
        ((:type button :props (:label "Introduce yourself in your own words" :action (emit about-introduce)
                               :info "A few sentences; the model sorts them into the fields"))
         ,@(when (horizon-about)
             '((:type button :props (:label "Forget all of it" :action (emit about-forget)))))))
       ,@(options (format "The model: %s" (horizon-model-label)) :model (horizon-pref :model horizon-model)
                  (cons (list nil "Opus, the newest" "Strong, composes well; goes on to a new version by itself")
                        (append horizon-models
                                ;; One typed in by name is shown too.
                                (when-let* ((own (horizon-pref :model horizon-model))
                                            ((not (assq own horizon-models))))
                                  (list (list own (symbol-name own) "Named by you"))))))
       (:type button :props (:label "Another model, by name…" :action (emit select-model)
                             :info "Any name the agent takes; also M-x horizon-select-model"))
       ,@(options "How hard it thinks" :effort (horizon-pref :effort horizon-effort) horizon-efforts)
       ,@(options "Lessons composed at a time" :width (horizon-pref :width horizon-author-width)
                  '((1 "One" "One after the other: each is told the shapes of all before it, so no two are alike; a whole course takes longest")
                    (2 "Two" "Two at a time: as it was measured, a good balance")
                    (4 "Four" "Four at a time: a whole course is there in half the time of two; the model writes each as fast as alone, but those made side by side do not know of each other's shape")))
       (:type text :props (:text "*The tutor*"))
       (:type text :props (:tone dim :text ,(or (horizon-pref :tutor)
                                                "As it is: plain and direct. Say how it should be, in your words: patient, strict, with dry humour, in another language.")))
       (:type button :props (:label "Say how the tutor should be" :action (emit tutor)))
       (:type text :props (:text ,(format "*Who answers:* %s" (horizon-tutor-label))))
       (:type text :props (:tone dim :text "A tutor of your own has a name, a manner, rules it keeps, and things it knows: a PDF, your notes, any text. You say in your words who it is; it is a file you can read and change."))
       (:type row :children
        ((:type button :props (:label "Make a tutor" :action (emit new-tutor)
                               :info "Say who it is, expert in what, how it speaks; hand it a file to know"))
         ,@(when (horizon-tutors)
             `((:type button :props (:label "Choose who answers" :action (emit choose-tutor)))
               (:type button :props (:label "Open a tutor's file" :action (emit open-tutor)))))))
       (:type text :props (:text "*Every lesson*"))
       (:type text :props (:tone dim :text ,(or (horizon-pref :wishes)
                                                "No standing wish. Say how you learn best: reading first, an example from real life before the theory, more pictures, no multiple choice. Lessons composed from then on follow it; one lesson can be composed anew from its last view or with R.")))
       (:type button :props (:label "Say how every lesson should be" :action (emit wishes)))
       (:type text :props (:tone dim :text ,(format "Courses are Org files in %s. What you learned is in %s."
                                                    (abbreviate-file-name horizon-directory)
                                                    (abbreviate-file-name horizon-state-directory))))))))

(provide 'horizon-views)
;;; horizon-views.el ends here
