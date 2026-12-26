;;; horizon.el --- Learn anything, in lessons composed for you -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Horizon makes courses for one learner.  You say what you want to learn;
;; it asks what it must know and tests where you stand; a model plans the
;; course and composes every lesson as interactive screens from a library
;; of parts (`horizon-ui'), each lesson in the shape its content calls for.
;; Once made, a course is a file and needs no connection.  What you
;; answered comes back for review when you are about to forget it.
;;
;; M-x horizon is the way in.  Everything shown is made of the same parts,
;; so everything is reached the same way: mouse, TAB and RET, the line at
;; the top, `m' and `?' for menus.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-session)
(require 'horizon-author)
(require 'horizon-mascot)
(require 'horizon-tips)
(require 'horizon-indicator)
(require 'horizon-prompt)

(declare-function evil-make-overriding-map "ext:evil-core")
(declare-function evil-set-initial-state "ext:evil-core")
;; Asking about what is on screen is loaded when it is first used.
(autoload 'horizon-ask "horizon-ask" nil t)
(autoload 'horizon-ask-menu "horizon-ask")
(autoload 'horizon-matches "horizon-match" nil t)
(declare-function horizon-map "horizon-views")
(declare-function horizon-timeline "horizon-views")
(declare-function horizon-analytics "horizon-views")
(declare-function horizon-points "horizon-points")
(declare-function horizon-gallery "horizon-views")
(declare-function horizon-settings "horizon-views")
(declare-function horizon-progress "horizon-views")
(declare-function horizon-usage "horizon-usage")
(declare-function horizon-course-usage "horizon-usage")
(declare-function horizon-footprint "horizon-footprint")
(declare-function horizon-versions-emit "horizon-versions")
(declare-function horizon-introduce-yourself "horizon-views" (words))

(defconst horizon-home-buffer "*horizon-home*")

(defvar horizon--busy nil
  "What is being made right now: an alist of a course's id to a sentence.")

;;;; The home view

(defun horizon--lesson-node (course lesson)
  (let* ((done (horizon-lesson-done-p course lesson))
         (ready (horizon-lesson-ready-p lesson)))
    `(:type button
      :props (:label ,(concat (cond (done "✓ ") (ready "▸ ") (t "… ")) (plist-get lesson :title))
              :tone ,(cond (done 'good) (ready 'plain) (t 'question))
              :action (emit lesson ,(plist-get course :id) ,(plist-get lesson :id))
              :menu (,@(when ready
                         `(("Customize it, in my words…"
                            . (emit versions lesson-customize ,(plist-get course :id) ,(plist-get lesson :id)))))
                     ("Its timeline" . (emit versions lesson-timeline ,(plist-get course :id) ,(plist-get lesson :id))))
              :info ,(concat (or (plist-get lesson :objective) "")
                             (cond (done "  (done; once more)") (ready "")
                                   (t "  (not composed yet: it is made when you open it, or with all the others at once)")))))))

(defun horizon--minutes (seconds)
  "SECONDS as a learner reads a wait: about so many minutes."
  (let ((minutes (max 1 (round seconds 60.0))))
    (if (= minutes 1) "about a minute" (format "about %d minutes" minutes))))

(defun horizon--composing-nodes (course)
  "What there is to say and do about the lessons of COURSE not composed yet.
While they are being made: how far that is.  Else, if some are missing: a
button that has all of them made at once, so that nothing waits later."
  (let* ((outlook (horizon-author-outlook course)) (id (plist-get course :id))
         (ready (plist-get outlook :ready)) (all (plist-get outlook :all)) (missing (- all ready)))
    (cond ((= missing 0) nil)
          ((plist-get outlook :whole)
           `((:type progress
              :props (:label ,(format "Composed: %d of %d lessons, %s left" ready all
                                      (horizon--minutes (plist-get outlook :seconds)))
                      :value ,ready :max ,(max 1 all)
                      :info ,(horizon--composing-words course outlook)
                      :action (emit progress) :does "every request, its time and its tokens"
                      :menu (("Stop after the lessons under way" . (emit compose-stop ,id)))))
             (:type text
              :props (:tone dim
                      :text "The whole course is being composed; you are told when it is there. A lesson that is ready can be begun now."))))
          ((> (plist-get outlook :flying) 0)
           '((:type text :props (:tone accent :text "A lesson is being composed…"))))
          (t `((:type row :children
                ((:type button
                  :props (:label ,(if (= missing 1) "Compose the lesson that is missing"
                                    (format "Compose all %d lessons that are missing" missing))
                          :action (emit compose ,id)
                          :info ,(format "So that nothing has to be made while you learn, and the course works without the model; takes %s"
                                         (horizon--minutes (* 150.0 (ceiling missing (float (max 1 horizon-author-width)))))))))))))))

(defun horizon--composing-words (course outlook)
  "How far COURSE is composed, by OUTLOOK, in detail for the echo area."
  (let* ((making (mapcar (lambda (id) (or (plist-get (horizon-course-lesson course id) :title) id))
                         (plist-get outlook :making)))
         (usage (horizon-author-usage)))
    (concat (if making (format "under way: %s" (string-join making ", ")) "none under way")
            (if-let* ((each (plist-get outlook :each))) (format "; a lesson took %d s so far" (round each)) "")
            (if-let* ((failed (plist-get outlook :failed))) (format "; %d could not be made" (length failed)) "")
            (format "; %s tokens in, %s out in this Emacs"
                    (horizon-indicator-count (plist-get usage :input))
                    (horizon-indicator-count (plist-get usage :output))))))

(defun horizon--course-node (course)
  (pcase-let* ((`(,done . ,all) (horizon-course-progress course))
               (next (horizon-course-next-lesson course))
               (id (plist-get course :id))
               (busy (cdr (assoc id horizon--busy))))
    `(:type card :id ,(concat "course-" id)
      :props (:title ,(plist-get course :title)
              :icon (,@(horizon-course-icon course) :action (emit icon ,id)
                     :does "choose another, or have one drawn"))
      :children
      (,@(when (plist-get course :summary)
           `((:type text :props (:tone dim :text ,(plist-get course :summary)))))
       (:type progress
        :props (:label ,(format "%d of %d lessons" done all) :value ,done :max ,(max 1 all)
                :info ,(format "%d done%s%s" done
                               (if next (format ", next \"%s\"" (plist-get next :title)) ", all of them")
                               (let ((outlook (horizon-author-outlook course)))
                                 (if (< (plist-get outlook :ready) (plist-get outlook :all))
                                     (format "; %d of %d composed" (plist-get outlook :ready) (plist-get outlook :all))
                                   "; every lesson is composed, the course works without the model")))
                :action (emit progress) :does "how far everything is, in detail"))
       ,@(or (horizon--composing-nodes course)
             (when busy `((:type text :props (:tone accent :text ,busy)))))
       (:type row :children
        (,@(when next
             `((:type button :props (:label ,(format "%s: %s" (if (> done 0) "Go on" "Start") (plist-get next :title))
                                     :tone good :action (emit lesson ,id ,(plist-get next :id))))))
         (:type button :props (:label "Introduction" :action (emit introduction ,id)
                               :info "Why it is worth it, where it is used, and the plan of the course"))
         (:type button :props (:label "Icon" :action (emit icon ,id)
                               :info "The picture the course is known by: have one drawn, or choose one"))
         (:type button :props (:label "Open the file" :action (emit file ,id)
                               :info "The course is an Org file you can read and change"))
         (:type button :props (:label "Customize…" :action (emit versions course-customize ,id)
                               :info "Say in your words what should be different about the plan: more, less, another order, another weight. What it was before is kept in its timeline"))
         (:type button :props (:label "Timeline" :action (emit versions course-timeline ,id)
                               :info "The states this course was in, each to read and to bring back"))
         (:type button :props (:label "Tokens" :action (emit course-usage ,id)
                               :info "What the model took for this course, lesson by lesson, and of what its requests were made"))
         (:type button :props (:label "Made with" :action (emit footprint ,id)
                               :info "With what this course and each lesson were made: the model, how hard it thought, when, and word for word what was sent (instructions, request, what was told about you)"))
         (:type button :props (:label "Give away" :action (emit export ,id)
                               :info "Write the course to a file for someone else: the lessons, without your answers, questions and progress"))
         (:type button :props (:label "Remove" :tone plain :action (emit remove ,id)
                               :info "Take the course off your courses. Nothing is lost: it lies among the removed ones and comes back with what you did in it"))))
       (:type fold :id ,(concat "lessons-" id) :props (:label "All lessons")
        :children
        ,(cl-loop for unit in (plist-get course :units)
                  append (cons `(:type heading :props (:level 2 :text ,(plist-get unit :title)))
                               (mapcar (lambda (lesson) (horizon--lesson-node course lesson))
                                       (plist-get unit :lessons)))))))))

(defvar horizon--sorting nil
  "Non-nil while the home view shows the courses as lines to put in order.")

(defun horizon--course-sort-node (course)
  "COURSE as one line of the home view while the courses are put in order."
  (let ((id (plist-get course :id)))
    `(:type row :id ,(concat "sort-" id)
      :children
      ((:type button :id ,(concat "sort-up-" id)
        :props (:label "↑" :action (emit move ,id up) :info "One place up  (M-↑)"))
       (:type button :id ,(concat "sort-down-" id)
        :props (:label "↓" :action (emit move ,id down) :info "One place down  (M-↓)"))
       (:type button :id ,(concat "sort-top-" id)
        :props (:label "⤒" :tone plain :action (emit move ,id top) :info "To the top"))
       (:type button :id ,(concat "sort-bottom-" id)
        :props (:label "⤓" :tone plain :action (emit move ,id bottom) :info "To the bottom"))
       (:type button :id ,(concat "sort-name-" id)
        :props (:label ,(plist-get course :title) :tone plain :action (emit sort-how)
                :info "Drag it onto another course to put it there"))))))

(defun horizon--order-nodes (courses)
  "What the home view says about the order of COURSES, above them."
  (when (cdr courses)
    `((:type row :children
       ((:type button :id "order"
         :props (:label ,(if horizon--sorting "Done" "Put in order") :tone ,(if horizon--sorting 'good 'plain)
                 :action (emit sort)
                 :info ,(if horizon--sorting "Show the courses whole again"
                          "Put your courses in the order you want")))
        ,@(when (and horizon--sorting (horizon-pref :course-order))
            '((:type button :id "order-forget"
               :props (:label "Newest first again" :tone plain :action (emit sort-forget)
                       :info "Forget your order: the course worked on last comes first"))))))
      ,@(when horizon--sorting
          '((:type text
             :props (:tone dim
                     :text "↑ ↓ move a course, or drag its name onto another. M-↑ and M-↓ on a course do it at any time.")))))))

(defvar horizon--about-later nil
  "Non-nil: the learner put the introduction off until Emacs is started anew.")

(defvar horizon--questions nil
  "The questions of the course asked for last, until it is planned.
A plist :request :topic :questions :material.")

(defun horizon--home-tree ()
  (let* ((courses (horizon-courses))
         (due (length (horizon-memories-due)))
         (xp (or (plist-get (horizon-state) :xp) 0))
         (level (horizon-level xp))
         (todo (plist-get (horizon-state) :todo)))
    `(:type stack :props (:gap 1)
      :children
      (,(horizon-place-heading 'horizon)
       ,@(when-let* ((mascot (horizon-mascot-node due))) (list mascot))
       ,@(when-let* ((tip (horizon-tips-node 'home))) (list tip))
       (:type row :children
        ((:type stat :props (:label "Due for review" :value ,due
                             :note ,(if (> due 0) "r starts the review" "nothing to repeat now")))
         ,@(unless (eq horizon-gamification 'off)
             `((:type stat :props (:label "Level" :value ,(car level)
                                   :note ,(format "%d of %d points to the next" (nth 1 level) (nth 2 level))
                                   :info ,(format "%d points in all; %d more make level %d"
                                                  xp (- (nth 2 level) (nth 1 level)) (1+ (car level)))
                                   :action (emit points) :does "shows how the points came about"
                                   :menu (("Points and level, closely" . (emit points))
                                          ("Timeline: what you did" . (emit timeline))
                                          ("Analytics" . (emit analytics))
                                          ("Settings: how much of this is shown" . (emit settings)))))))
         ,@(when (horizon-streaks-p)
             `((:type stat :props (:label "Days in a row" :value ,(horizon-streak (horizon-active-days))
                                   :info "The days up to today on which you did something here, without a gap"
                                   :action (emit points) :does "shows the days, one by one"
                                   :menu (("Points and level, closely" . (emit points))
                                          ("Settings: whether this is shown" . (emit settings)))))))
         ,@(when (horizon-energy-on-p)
             `((:type stat :props (:label "Energy"
                                   :value ,(format "%d of %d" (horizon-energy) (car horizon-energy-size))
                                   :note ,(if-let* ((wait (horizon-energy-wait)))
                                              (format "one more in %d min, or by a review" wait)
                                            "full")))))
         ;; Where there is room left: one number worth knowing, in turn.
         ,@(when-let* ((insight (horizon-insight-node))) (list insight))))
       ,@(when (eq horizon-gamification 'full)
           `((:type row :children
              ,(mapcar (lambda (badge)
                         `(:type badge :props (:text ,(if (plist-get badge :earned) (plist-get badge :name)
                                                        (format "%s %d/%d" (plist-get badge :name)
                                                                (plist-get badge :have) (plist-get badge :need)))
                                               :tone ,(if (plist-get badge :earned) 'good 'plain))))
                       (horizon-badges)))))
       (:type row :children
        ((:type button :props (:label "New course" :tone good :action (emit new)
                               :info "Say what you want to learn; a course is made for you"))
         (:type button :props (:label "Matches" :action (emit matches)
                               :info "Courses that could suit you, one card at a time; an agent finds them from what you learn and work with"))
         ,@(when (> due 0)
             `((:type button :props (:label ,(format "Review (%d)" due) :action (emit review)))))
         (:type button :props (:label "Map of concepts" :action (emit map)
                               :info "What you know, what is due, what could come next"))
         (:type button :props (:label "Timeline" :action (emit timeline)))
         (:type button :props (:label "Analytics" :action (emit analytics)))
         (:type button :props (:label "Parts" :action (emit gallery)
                               :info "Every part lessons are composed from, to try out"))
         (:type button :props (:label "Settings" :action (emit settings)))))
       ,@(unless (or (horizon-about) (horizon-pref :about-asked) horizon--about-later)
           '((:type callout
              :props (:tone note :title "Who are you?"
                      :text "Horizon knows nothing about you yet. A few words on what you do, what you like and which languages you speak, and examples, language and tone are chosen for you. All of it is optional. It stays in your state file and is told to the model with each request."))
             (:type row :children
              ((:type button :props (:label "Introduce yourself" :action (emit about-introduce)
                                     :info "In your own words, as much or as little as you like"))
               (:type button :props (:label "Later" :action (emit about-later)
                                     :info "Asked again when Emacs was started anew"))
               (:type button :props (:label "Do not ask" :action (emit about-never)
                                     :info "The fields stay in the settings, should you want them"))))))
       ,@(when horizon--questions
           `((:type callout
              :props (:tone note :title "Questions are waiting"
                      :text ,(format "For the course you asked for: %s" (plist-get horizon--questions :topic))))
             (:type row :children
              ((:type button :props (:label "Answer them" :tone good :action (emit questions)))
               (:type button :props (:label "Drop them" :tone plain :action (emit drop-questions)
                                     :info "No course is made from them"))))))
       ,@(horizon--order-nodes courses)
       ,@(if courses (mapcar (if horizon--sorting #'horizon--course-sort-node #'horizon--course-node)
                             courses)
           `((:type callout
              :props (:tone tip :title "No course yet"
                      :text "Press *n* and say what you want to learn: a topic, a skill, a question. Horizon asks what it needs to know, finds out where you stand, and composes a course for you."))))
       (:type row :children
        ((:type button :props (:label "Something to read" :tone plain :action (emit material)
                               :info "An article, a cheat sheet, snippets, a worked example: say what, and it is written for you as an Org file"))
         (:type button :props (:label "Shelves" :tone plain :action (emit shelves)
                               :info "Courses others made, in git repositories you add; take one in with a click"))
         (:type button :props (:label "Take in a course from a file" :tone plain :action (emit import)
                               :info "A course someone gave you; it begins without progress"))
         ,@(when-let* ((removed (horizon-removed-courses)))
             `((:type button :props (:label ,(format "Removed (%d)" (length removed)) :tone plain
                                     :action (emit removed)
                                     :info "The courses you removed: bring one back, or delete it for good"))))))
       ,@(when todo
           `((:type heading :props (:level 2 :text "Wanted to learn"))
             ,@(mapcar (lambda (topic)
                         `(:type button :props (:label ,(concat "＋ " topic) :action (emit new ,topic))))
                       todo)))))))

(defun horizon--home-bar ()
  (list (list "o" "new course" #'horizon-new-course "say what you want to learn")
        (list "r" "review" #'horizon-session-review "repeat what is due")
        (list "q" "leave" #'quit-window)))

(defconst horizon-places
  '((horizon "horizon" "Horizon" "your courses and what is due")
    (horizon-map "map" "Map of concepts" "what you know, what is due, what can come next")
    (horizon-timeline "hourglass" "Timeline" "what you did, day by day")
    (horizon-analytics "chart" "Analytics" "how learning goes, and how lessons were composed")
    (horizon-matches "heart" "Matches" "courses that could suit you, one card at a time")
    (horizon-points "star" "Points and level" "how the points came about, day by day, and what follows")
    (horizon-progress "gear" "What is being made" "the requests that wait, and how far every course is")
    (horizon-usage "lightning" "What the model took" "tokens, time and worth, in depth")
    (horizon-gallery "puzzle" "Parts" "every part lessons are composed from, to try out")
    (horizon-shelves "book" "Shelves" "courses others made, to take in")
    (horizon-notebook "brain" "What Horizon remembers" "notes about you that go with every request")
    (horizon-settings "key" "Settings" "how Horizon is for you")
    (horizon-itself "compass" "Horizon itself" "what it is, what there is of it here, where it lies"))
  "The views of Horizon: the command that shows one, its icon, its name,
and what it shows.")

(defun horizon-places-menu ()
  "The views of Horizon as entries of a menu."
  (mapcar (lambda (place) (cons (nth 2 place) (car place))) horizon-places))

(defun horizon-place-heading (command &optional title)
  "The heading of the view COMMAND shows, TITLE if it is not its name.
Its icon stands before it.  A click on it leads home, and at home to what
Horizon is; the right click offers every view."
  (let ((place (assq command horizon-places)) (home (eq command 'horizon)))
    `(:type heading
      :props (:text ,(or title (nth 2 place) "Horizon")
              ,@(when place
                  (list :icon (nth 1 place)
                        :action (if home 'horizon-itself 'horizon)
                        :does (if home "what Horizon is and where it lies" "back to your courses")
                        :info (nth 3 place)
                        :menu (horizon-places-menu)))))))

(declare-function horizon-itself "horizon-views")
(declare-function horizon-removed "horizon-views")

;;;###autoload
(defun horizon-remove-course (course)
  "Take COURSE off your courses.
Nothing is lost by it: the course lies among the removed ones
\(`horizon-removed') with all its lessons, strata is given its text where
it records, and what you did in it is there again when it comes back
\(`horizon-restore-course').  Lessons still to be composed are not."
  (interactive (list (horizon--read-course "Remove the course: ")))
  (unless course (user-error "No such course"))
  (horizon-author-stop course)
  (horizon-course-remove course)
  (when (get-buffer horizon-home-buffer) (horizon--refresh-home))
  (message "Removed \"%s\". %s brings it back." (plist-get course :title)
           (substitute-command-keys "\\[horizon-restore-course]")))

;;;###autoload
(defun horizon-restore-course (removed)
  "Bring the removed course REMOVED back: the last one removed, when called
by its key; with a prefix argument one is chosen."
  (interactive
   (let* ((all (or (horizon-removed-courses) (user-error "No course was removed")))
          (names (mapcar (lambda (one)
                           (cons (format "%s  (removed %s)" (plist-get one :title)
                                         (format-time-string "%F %R" (plist-get one :time)))
                                 one))
                         all)))
     (list (if current-prefix-arg
               (cdr (assoc (completing-read "Bring back: " names nil t) names))
             (car all)))))
  (let ((course (horizon-course-restore removed)))
    (when (get-buffer horizon-home-buffer) (horizon--refresh-home))
    (message "\"%s\" is back, with what you did in it." (plist-get course :title))
    course))

(defun horizon--home-emit (name &rest arguments)
  (pcase name
    ('new (horizon-new-course (car arguments)))
    ('questions (horizon-resume-intake))
    ('introduction (horizon-introduction (horizon-course (car arguments))))
    ('icon (horizon-icons (horizon-course (car arguments))))
    ('compose (horizon-compose-all (horizon-course (car arguments))))
    ('compose-stop (horizon-author-stop (horizon-course (car arguments))) (horizon))
    ('progress (require 'horizon-views) (horizon-progress))
    ('usage (require 'horizon-usage) (horizon-usage))
    ('course-usage (require 'horizon-usage) (horizon-course-usage (horizon-course (car arguments))))
    ('footprint (require 'horizon-footprint) (horizon-footprint (horizon-course (car arguments))))
    ('versions (require 'horizon-versions) (apply #'horizon-versions-emit arguments))
    ('drop-questions (setq horizon--questions nil) (horizon))
    ('review (horizon-session-review))
    ;; The mascot jumps and says its next remark; then it is as it was.
    ('mascot-poke (horizon-mascot-poke)
                  (horizon)
                  (run-at-time (+ horizon-mascot-poke-seconds 0.1) nil #'horizon--refresh-home))
    ('mascot-how (horizon-set-pref :mascot (car arguments)) (horizon-save) (horizon))
    ('mascot-smoother (horizon-mascot-smoother (car arguments)) (horizon))
    ('mascot-make (call-interactively #'horizon-mascot-make))
    ('mascot-customize (let ((horizon-mascot-customize-worn t)) (call-interactively #'horizon-mascot-customize)))
    ('mascot-customize-other (call-interactively #'horizon-mascot-customize))
    ('mascot-earlier (call-interactively #'horizon-mascot-back) (horizon))
    ('tip (apply #'horizon-tips-emit arguments))
    ('insight (apply #'horizon-insight-emit arguments))
    ('mascot-reset (horizon-mascot-reset) (horizon))
    ('lesson (horizon-open-lesson (horizon-course (nth 0 arguments)) (nth 1 arguments)))
    ('file (find-file-other-window (horizon-course-file (horizon-course (car arguments)))))
    ('export (let ((course (horizon-course (car arguments))))
               (horizon-export-course course (horizon--read-export-file course))))
    ('import (call-interactively #'horizon-import-course))
    ('remove (horizon-remove-course (horizon-course (car arguments))))
    ('sort (setq horizon--sorting (not horizon--sorting)) (horizon--refresh-home))
    ('sort-forget (horizon-course-order-forget) (horizon--refresh-home))
    ('sort-how (message "Drag it onto another course, or use ↑ and ↓"))
    ('move (horizon--move-course (nth 0 arguments) (nth 1 arguments)))
    ('removed (require 'horizon-views) (horizon-removed))
    ('material (call-interactively #'horizon-write-material))
    ('shelves (require 'horizon-views) (horizon-shelves))
    ('map (require 'horizon-views) (horizon-map))
    ('timeline (require 'horizon-views) (horizon-timeline))
    ('analytics (require 'horizon-views) (horizon-analytics))
    ('matches (horizon-matches))
    ('points (require 'horizon-points) (horizon-points))
    ('gallery (require 'horizon-views) (horizon-gallery))
    ('about-introduce (require 'horizon-views) (call-interactively #'horizon-introduce-yourself))
    ('about-later (setq horizon--about-later t) (horizon))
    ('about-never (horizon-set-pref :about-asked t) (horizon))
    ('settings (require 'horizon-views) (horizon-settings))))

(defun horizon--key (key otherwise)
  "A command for KEY: what the line at the top says it does, else OTHERWISE.
The views in the home buffer name their own keys there (leave, back,
begin); a key does what the line says, never something else."
  (lambda ()
    (interactive)
    (if-let* ((bar (plist-get horizon-ui-host :bar))
              (entry (assoc key (funcall bar))))
        (horizon-ui--do (nth 2 entry))
      (call-interactively otherwise))))

(defvar evil-normal-state-map)

(defun horizon--key-elsewhere (key)
  "A command that does what KEY does where Horizon's views are not."
  (lambda ()
    (interactive)
    (let ((command (or (and (bound-and-true-p evil-local-mode) (boundp 'evil-normal-state-map)
                            (lookup-key evil-normal-state-map (kbd key)))
                       (lookup-key global-map (kbd key)))))
      (if (and (commandp command) (not (eq command 'self-insert-command)))
          (call-interactively command)
        (user-error "%s does nothing here; ? shows what does" key)))))

(defun horizon--course-of-key (key)
  "The id of the course the place KEY of the home view belongs to, or nil."
  (cl-loop for course in (horizon-courses)
           for id = (plist-get course :id)
           when (or (horizon-ui-within-p key (concat "sort-" id))
                    (horizon-ui-within-p key (concat "course-" id)))
           return id))

(defun horizon--move-course (id where)
  "Move the course ID to WHERE (see `horizon-course-move') and show it."
  (let ((title (plist-get (horizon-course id) :title)))
    (if (not (horizon-course-move id where))
        (message "\"%s\" is there already" title)
      (horizon--refresh-home)
      (message "\"%s\" is number %d of your courses now" title
               (1+ (cl-position id (horizon-courses)
                                :key (lambda (course) (plist-get course :id)) :test #'equal))))))

(defun horizon-course-up ()
  "Move the course the cursor is on one place up among your courses."
  (interactive)
  (horizon--move-course (or (horizon--course-of-key horizon-ui--focus)
                            (user-error "The cursor is on no course"))
                        'up))

(defun horizon-course-down ()
  "Move the course the cursor is on one place down among your courses."
  (interactive)
  (horizon--move-course (or (horizon--course-of-key horizon-ui--focus)
                            (user-error "The cursor is on no course"))
                        'down))

(defun horizon--course-on-line (posn)
  "The id of the course whose line the mouse position POSN is on, or nil."
  (when-let* ((point (posn-point posn)) ((integerp point)))
    (save-excursion
      (goto-char point)
      (let ((at (line-beginning-position)) (end (line-end-position)) found)
        (while (and (not found) (< at end))
          (when-let* ((place (get-text-property at 'horizon-ui-place)))
            (setq found (horizon--course-of-key (horizon-ui--key place))))
          (setq at (or (next-single-property-change at 'horizon-ui-place nil end) end)))
        found))))

(defun horizon-course-drop (event)
  "Put the course dragged where it was let go of; EVENT is the drag.
That is while the courses are put in order, from the line of one course to
the line of another.  Any other drag is a click where it began."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (pair (and horizon--sorting (windowp window) (eq window (posn-window (event-end event)))
                    (with-selected-window window
                      (cons (horizon--course-on-line (event-start event))
                            (horizon--course-on-line (event-end event)))))))
    (if (not (and (car pair) (cdr pair) (not (equal (car pair) (cdr pair)))))
        (horizon-ui-click event)
      (with-selected-window window
        (let* ((ids (mapcar (lambda (course) (plist-get course :id)) (horizon-courses)))
               (down (< (cl-position (car pair) ids :test #'equal)
                        (cl-position (cdr pair) ids :test #'equal))))
          (setq horizon-ui--focus (list (concat "sort-name-" (car pair))))
          (horizon--move-course (car pair) (cons (if down 'after 'before) (cdr pair))))))))

(defvar horizon-home-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map horizon-ui-view-mode-map)
    ;; No key here takes a letter that moves the cursor (h j k l w b e n g).
    (define-key map (kbd "o") (horizon--key "o" #'horizon-new-course))
    (define-key map (kbd "r") (horizon--key "r" #'horizon-session-review))
    (define-key map (kbd "c") (horizon--key "c" #'horizon))
    (define-key map (kbd "q") (horizon--key "q" #'quit-window))
    (define-key map (kbd "a") (horizon--key "a" #'horizon-ask))
    ;; Keys only some views name in their line at the top (the cards of
    ;; the matches): elsewhere they do what they do without Horizon.
    (dolist (key '("x" "s" "d" "u" "p" "i"))
      (define-key map (kbd key) (horizon--key key (horizon--key-elsewhere key))))
    (define-key map (kbd "g r") #'horizon-again)
    (define-key map (kbd "M-<up>") #'horizon-course-up)
    (define-key map (kbd "M-<down>") #'horizon-course-down)
    (define-key map (kbd "M-k") #'horizon-course-up)
    (define-key map (kbd "M-j") #'horizon-course-down)
    (define-key map (kbd "<drag-mouse-1>") #'horizon-course-drop)
    map)
  "Keys of Horizon's home view.")

(define-derived-mode horizon-home-mode horizon-ui-view-mode "Horizon"
  "Horizon's home view.
\\{horizon-home-mode-map}")

(with-eval-after-load 'evil
  (evil-set-initial-state 'horizon-home-mode 'normal)
  (evil-make-overriding-map horizon-home-mode-map 'normal))

(defvar horizon--in-place nil
  "Non-nil while a view is drawn into the home buffer without going there.
For what arrives from the model while the learner is somewhere else.")

(defvar-local horizon--waiting nil
  "What the home buffer waits for while it shows \"One moment\"; else nil.")

(defvar-local horizon--overview nil
  "The function that drew the overview the home buffer shows; else nil.
So that an overview that keeps itself up to date never draws itself over
what was shown after it: a wait, an introduction, the home view.")

(defun horizon--show (tree &optional host keep)
  "Show TREE in the home buffer with HOST.
It is shown from its top, unless KEEP says that it is the view that was
there, drawn again."
  (let ((buffer (get-buffer-create horizon-home-buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'horizon-home-mode) (horizon-home-mode))
      (setq horizon-ui-host
            (or host (list :emit #'horizon--home-emit :bar #'horizon--home-bar
                           :menu #'horizon-ask-menu))
            horizon--waiting nil horizon--overview nil)
      ;; What a prompt said about its model holds for what is done in the
      ;; view its answer brought: the questions before a course, and on.
      (when-let* ((said horizon-author-directives)
                  (emit (plist-get horizon-ui-host :emit)))
        (setq horizon-ui-host
              (plist-put (copy-sequence horizon-ui-host) :emit
                         (lambda (&rest arguments)
                           (let ((horizon-author-directives said)) (apply emit arguments))))))
      (unless horizon--in-place (pop-to-buffer-same-window buffer))
      (horizon-ui-set-tree tree))
    (unless keep (horizon--to-top))
    ;; A tip where the view has room for one; after the view is there.
    (run-at-time 0 nil #'horizon-tips-look)
    (run-at-time 0 nil #'horizon-insight-look)
    buffer))

(defvar horizon--home-shown nil "Non-nil while the home buffer shows the home view itself.")

(defun horizon--to-top ()
  "Show the home buffer from its top: for a view that was not there before."
  (when-let* ((buffer (get-buffer horizon-home-buffer)))
    (with-current-buffer buffer (goto-char (point-min)))
    (dolist (window (get-buffer-window-list buffer nil t))
      (set-window-point window (point-min))
      (set-window-start window (point-min)))))

(defun horizon-apply-prefs ()
  "Let what the learner chose in the settings take effect.
What was never chosen there stays as the options say."
  (setq horizon-gamification (horizon-pref :gamification horizon-gamification)
        horizon-ui-frontend (horizon-pref :frontend horizon-ui-frontend)
        horizon-author-lisp (horizon-pref :lisp horizon-author-lisp)
        horizon-model (horizon-pref :model horizon-model)
        horizon-effort (horizon-pref :effort horizon-effort)
        horizon-author-width (horizon-pref :width horizon-author-width)))

;;;###autoload
(defun horizon ()
  "Show Horizon: your courses, what is due, and the way to a new course."
  (interactive)
  (horizon-apply-prefs)
  (let* ((buffer (get-buffer horizon-home-buffer))
         (was (and buffer (buffer-local-value 'horizon--home-shown buffer)))
         (focus (and was (buffer-local-value 'horizon-ui--focus buffer))))
    (horizon--show (horizon--home-tree) nil was)
    (with-current-buffer horizon-home-buffer
      (setq-local horizon--home-shown t)
      (when focus (setq horizon-ui--focus focus) (horizon-ui-render)))))

(declare-function horizon-views-refresh "horizon-views")
(declare-function horizon-shelves "horizon-shelf")

(defun horizon-again ()
  "Read and draw again what the home buffer shows: the home view or an overview."
  (interactive)
  (if (or horizon--home-shown (not (fboundp 'horizon-views-refresh))) (horizon)
    (horizon-views-refresh)))

(defun horizon--refresh-home (&rest _)
  "Draw the home view again if it is on screen."
  (when-let* ((buffer (get-buffer horizon-home-buffer))
              ((get-buffer-window buffer))
              ((buffer-local-value 'horizon--home-shown buffer)))
    (with-current-buffer buffer
      (let ((focus horizon-ui--focus) (values horizon-ui--values))
        (horizon-ui-set-tree (horizon--home-tree))
        (setq horizon-ui--values values horizon-ui--focus focus)
        (horizon-ui-render)))))

(setq horizon-home-function #'horizon)

;;;; Opening a lesson

(defun horizon--busy (course words)
  "Note that WORDS is what happens to COURSE now; nil: nothing any more."
  (setf (alist-get (plist-get course :id) horizon--busy nil 'remove #'equal) words)
  (horizon--refresh-home))

(defcustom horizon-notify-function #'horizon--notify
  "Called with a title and a sentence when something that took long is done.
That is: the whole of a course is composed, or could not be.  Nil: only the
echo area says so."
  :type '(choice function (const :tag "Only the echo area" nil)) :group 'horizon)

(declare-function notifications-notify "notifications" (&rest params))

(defun horizon--notify (title words)
  "Tell the desktop TITLE and WORDS, where it listens."
  (when (and (not noninteractive) (require 'notifications nil t) (getenv "DBUS_SESSION_BUS_ADDRESS"))
    (ignore-errors (notifications-notify :app-name "Horizon" :title title :body words))))

(defun horizon--refresh-introduction (course)
  "Draw the introduction of COURSE again if that is what is on screen."
  (when-let* ((buffer (get-buffer horizon-home-buffer))
              ((get-buffer-window buffer))
              (id (plist-get course :id))
              ((equal (plist-get (buffer-local-value 'horizon-ui--tree buffer) :id) (concat "introduction-of-" id))))
    (with-current-buffer buffer
      (let ((focus horizon-ui--focus) (values horizon-ui--values))
        (horizon-ui-set-tree (horizon--introduction-tree (or (horizon-course id) course)
                                                         (equal horizon--waiting (list 'introduction id))))
        (setq horizon-ui--values values horizon-ui--focus focus)
        (horizon-ui-render)))))

(defun horizon--progress (course words)
  "Show that WORDS happened to COURSE; say it aloud when all of it is done."
  (let ((end (string-match-p "\\`\\(Every\\|Stopped\\)" words)))
    (horizon--busy course (unless end words))
    (horizon--refresh-introduction course)
    (let ((message-log-max (and end message-log-max)))
      (message "Horizon: %s%s" (if end (format "\"%s\": " (plist-get course :title)) "") words))
    (when (and end horizon-notify-function)
      (funcall horizon-notify-function (plist-get course :title)
               (if (string-prefix-p "Every" words) "Every lesson is ready: nothing waits while you learn."
                 words)))))

(add-hook 'horizon-author-progress-functions #'horizon--progress)

(defun horizon-compose-all (course)
  "Have every lesson of COURSE composed that is not there yet.
So nothing has to be made while you learn, and the course works without the
model.  It goes on beside your work; you are told when it is done."
  (interactive (list (horizon--read-course "Compose every lesson of: ")))
  (let ((outlook (horizon-author-outlook course)))
    (cond ((= (plist-get outlook :ready) (plist-get outlook :all))
           (message "Horizon: every lesson of \"%s\" is there already" (plist-get course :title)))
          ((plist-get outlook :whole)
           (message "Horizon: \"%s\" is being composed: %d of %d lessons are ready" (plist-get course :title)
                    (plist-get outlook :ready) (plist-get outlook :all)))
          (t (horizon-author-rest course)
             (horizon--refresh-home) (horizon--refresh-introduction course)
             (message "Horizon: composing the %d lessons of \"%s\" that are missing; you are told when they are there"
                      (- (plist-get outlook :all) (plist-get outlook :ready)) (plist-get course :title))))))

(defun horizon--waiting-scene (title what)
  "The illustration of a wait for TITLE: what is made from what, to touch.
WHAT is what the model is asked for, as a request's :what says it.  It is
made here, without the model, and wears the colour TITLE's icon would."
  (let* ((hue (mod (or (plist-get (horizon-icon-for title) :hue) 0) 6))
         (model '(:shape gear :at (3.3 1.3 0) :size (1.5 0.3 1.5) :name "The model" :tone dark :move spin
                  :info "It works on this now; what it does at the moment is said below."))
         (you '(:shape sphere :at (9 0.3 0) :size (0.7 0.7 0.7) :name "You" :tone third :move bob
                :info "Nothing waits for you here: go on elsewhere, it opens by itself."))
         (things
          (pcase what
            ("the questions before a course"
             `((:shape box :at (0 1 0) :size (1.8 1.4 0.4) :name "Your words" :tone light
                :info "What you asked for, and what you handed over with it.")
               (:shape arrow :at (1.9 1.7 0) :to (3.1 1.7 0) :tone dark)
               ,model
               (:shape arrow :at (5.2 1.7 0) :to (6.4 1.7 0) :tone dark)
               (:shape cylinder :at (6.6 0.4 0) :size (0.7 0.7 0.9) :name "What you know" :tone second
                :info "A question on what you know of it already, so that nothing is too easy or too hard.")
               (:shape cylinder :at (6.6 1.4 0) :size (0.7 0.7 1.4) :name "What you want"
                :info "A question on what you want it for and how far it should lead.")
               (:shape cylinder :at (6.6 2.4 0) :size (0.7 0.7 0.6) :name "How you learn" :tone light
                :info "A question on how you like to learn; answer what you care about, skip the rest.")
               ,you))
            ("the plan of a course"
             `((:shape box :at (0 1 0) :size (1.8 1.4 0.4) :name "Your answers" :tone light
                :info "What you said: the plan is cut to it.")
               (:shape arrow :at (1.9 1.7 0) :to (3.1 1.7 0) :tone dark)
               ,model
               (:shape arrow :at (5.2 1.7 0) :to (6.4 1.7 0) :tone dark)
               (:shape box :at (6.5 0.8 0) :size (1.6 1.8 0.35) :name "The first unit"
                :info "The plan comes in units, each with its lessons; the first is the ground the others stand on.")
               (:shape box :at (6.6 0.9 0.35) :size (1.4 1.6 0.35) :name "The units after it" :tone light
                :info "Each unit builds on the one below it.")
               (:shape pyramid :at (6.75 1.05 0.7) :size (1.1 1.3 0.9) :name "Where it leads" :tone second
                :info "What you can do at the end: the plan is made backwards from there.")
               ,you))
            (_
             `((:shape box :at (0 0.8 0) :size (1.6 1.8 0.35) :name "The plan" :tone light
                :info "What this is to teach, and what came before it.")
               (:shape box :at (0.1 0.9 0.35) :size (1.4 1.6 0.35) :name "What you did so far"
                :info "Where you were quick and where you stumbled goes along, so that it fits you.")
               (:shape arrow :at (1.9 1.7 0) :to (3.1 1.7 0) :tone dark)
               ,model
               (:shape arrow :at (5.2 1.7 0) :to (6.4 1.7 0) :tone dark)
               (:shape box :at (6.5 0.4 0) :size (0.8 0.8 0.4) :name "The opening" :tone light
                :info "Something that makes curious before anything is explained.")
               (:shape box :at (6.5 1.3 0) :size (0.8 0.8 0.8) :name "Trying it"
                :info "Steps in which you do the thing yourself.")
               (:shape box :at (6.5 2.2 0) :size (0.8 0.8 1.2) :name "Proving it" :tone second
                :info "The last steps ask for it without help.")
               ,you)))))
    `(:type scene :id "horizon-waiting-scene"
      :props (:text ,(format "What is being made: %s." (or what "what you asked for"))
              :things ,things :hue ,hue :moving always :height 240))))

(defun horizon--waiting-tree (title words &optional what)
  "The view of a wait for TITLE, with WORDS on what happens.
WHAT is what the model is asked for, as a request's :what says it: the wait
then shows the time, how long such a thing usually takes, and what the
model does at the moment."
  (let ((since (float-time)))
    `(:type stack :children
      ((:type heading :props (:text ,title))
       ,(horizon--waiting-scene title what)
       (:type callout :props (:tone note :title "One moment" :text ,words))
       ;; Something to read while it is made.
       ,@(when-let* ((tip (horizon-tips-node 'wait))) (list tip))
       (:type activity
        :props (:label ,(if what (concat "Making " what) "Working")
                :since ,since
                ,@(when-let* ((usual (and what (horizon-author-usual what)))) (list :usual usual))
                ;; The request is sent after the wait is shown: looked for each time.
                :tell ,(lambda ()
                         (when-let* ((request (car (last (seq-filter (lambda (request) (>= (plist-get request :started) (- since 1)))
                                                                    (horizon-author-waiting what))))))
                           (horizon-author-telling request)))
                :info "It goes on while you do something else here; it opens by itself when it is there"
                :action (emit progress) :does "every request, its time and its tokens"))))))

(defun horizon--wait (title words &optional what)
  "Show that TITLE is being made, with WORDS; return what stands for the wait.
WHAT as for `horizon--waiting-tree'.  `horizon--arrived' takes what is
returned when the thing is there."
  (let ((token (list title)))
    (horizon--show (horizon--waiting-tree title words what))
    (with-current-buffer horizon-home-buffer
      (setq-local horizon--home-shown nil horizon--waiting token))
    token))

(defun horizon--arrived (token)
  "Where the learner is now that what TOKEN waited for is there.
`here': they look at the wait, go on in their window.  `behind': the wait
is still in the home buffer but they are elsewhere; draw there without
taking them along.  nil: the home buffer shows something else by now."
  (let ((buffer (get-buffer horizon-home-buffer)))
    (cond ((not (and buffer (eq token (buffer-local-value 'horizon--waiting buffer)))) nil)
          ((eq (window-buffer) buffer) 'here)
          (t 'behind))))

(defun horizon--back-home (how)
  "Put the home view where a wait was; HOW is what `horizon--arrived' said.
A wait never stays behind as if something were still being made."
  (if how (let ((horizon--in-place (eq how 'behind))) (horizon))
    (horizon--refresh-home)))

(defun horizon-open-lesson (course id)
  "Work through the lesson ID of COURSE; it is composed first if it has to be."
  (let ((lesson (horizon-course-lesson course id)))
    (cond ((null lesson) (user-error "No such lesson"))
          ((and (horizon-energy-on-p) (< (horizon-energy) 1)
                (not (horizon-lesson-done-p course lesson)))
           (user-error "No energy left: one more comes in %d min, or at once by a review (r)"
                       (or (horizon-energy-wait) 1)))
          ((horizon-lesson-ready-p lesson)
           (horizon-lesson-prepare lesson)
           (horizon-session-start course lesson))
          (t (let ((token (horizon--wait
                           (plist-get lesson :title)
                           "This lesson is being composed for you. That takes a minute or two; it opens by itself."
                           "a lesson")))
               ;; Ahead of the others, and not twice if it is on its way.
               (horizon-author-want
                course lesson
                (lambda (now why)
                  (let ((how (horizon--arrived token)))
                    (cond ((null now) (horizon--back-home how)
                           (message "Horizon: the lesson could not be composed: %s" why))
                          ((eq how 'here) (horizon-open-lesson now id))
                          ;; Elsewhere by now: the lesson does not open under
                          ;; their hands, the home view says that it is ready.
                          (t (horizon--back-home how)
                             (message "Horizon: \"%s\" is ready" (plist-get lesson :title))))))))))))

(defun horizon-lesson-anew (course lesson wish)
  "Have LESSON of COURSE composed anew, following WISH, and open it.
What was remembered of its exercises goes: they are no longer there."
  (let* ((course (horizon-course (plist-get course :id)))
         (lesson (horizon-course-lesson course (plist-get lesson :id))))
    (dolist (key '(:steps :lisp :scheme)) (plist-put lesson key nil))
    (plist-put lesson :wishes wish)
    (horizon-course-write course)
    (horizon-forget-lesson (plist-get course :id) (plist-get lesson :id))
    (horizon-open-lesson (horizon-course (plist-get course :id)) (plist-get lesson :id))))

(setq horizon-anew-function #'horizon-lesson-anew)

(setq horizon-next-lesson-function
      (lambda (course)
        (let* ((course (horizon-course (plist-get course :id)))
               (next (horizon-course-next-lesson course)))
          (if next (horizon-open-lesson course (plist-get next :id)) (horizon)))))

;;;; A new course



(defun horizon--intake-tree (intake)
  (let ((questions (plist-get intake :questions)))
    `(:type stack :props (:gap 1)
      :children
      ((:type heading :props (:text ,(format "A course on: %s" (plist-get intake :topic))))
       (:type text :props (:tone dim :text "A few questions first, so that the course fits you. The ones on the subject itself are there to find out where to begin: \"I don't know\" is a good answer."))
       ,@(cl-loop
          for question in questions
          collect
          (let ((id (plist-get question :id))
                (options (mapcar (lambda (option) (plist-get option :text)) (plist-get question :options))))
            (if (eq (plist-get question :kind) 'probe)
                `(:type choice :id ,id
                  :props (:label ,(plist-get question :question)
                          :options ,(append options '("I don't know")) :value ,(length options)))
              `(:type stack :props (:gap 0)
                :children
                ((:type ,(if (plist-get question :many) 'checks 'choice) :id ,id
                  :props (:label ,(plist-get question :question) :options ,options
                          ;; Nothing is chosen for the learner: an answer
                          ;; they did not give would shape the course.
                          ,@(unless (plist-get question :many) '(:value -1))))
                 ,@(when (plist-get question :why)
                     `((:type text :props (:tone dim :text ,(plist-get question :why)))))
                 (:type field :id ,(concat id "/own")
                  :props (:label "Or in your own words" :placeholder "optional")))))))
       (:type choice :id "horizon-scope"
        :props (:label "How far should it go?"
                :options ,(mapcar (lambda (scope) (format "%s: about %d lessons, %s"
                                                          (capitalize (symbol-name (car scope)))
                                                          (nth 2 scope) (nth 3 scope)))
                                  horizon-scopes)
                ;; As the prompt said it (@scope), else the middle one.
                :value ,(or (cl-position (plist-get horizon--questions :scope) horizon-scopes :key #'car) 1)))
       (:type field :id "horizon-wishes"
        :props (:label "Wishes for the lessons"
                :placeholder "optional: more code, no multiple choice, lots of pictures, …"))
       (:type button :props (:label "Make my course" :tone good :action (emit make)))))))

(defun horizon--mix-probes (intake)
  "INTAKE with the options of its probes in another order.
Whoever writes a question tends to write the right option first."
  (dolist (question (plist-get intake :questions) intake)
    (when (eq (plist-get question :kind) 'probe)
      (let ((options (plist-get question :options)))
        (plist-put question :options
                   (mapcar (lambda (n) (nth n options))
                           (horizon-ui-shuffled (length options)
                                                (concat (plist-get question :id)
                                                        (plist-get question :question))
                                                t)))))))

(defun horizon--intake-answers ()
  "What the learner answered in the intake shown: an alist for the author."
  (cl-loop for question in (plist-get horizon--questions :questions)
           collect
           (let* ((id (plist-get question :id)) (held (horizon-ui-held id))
                  (options (plist-get question :options))
                  (own (horizon-ui-held (concat id "/own"))))
             (cons id
                   (cond ((eq (plist-get question :kind) 'probe)
                          (and (integerp held) (< held (length options)) held))
                         ((and (stringp own) (not (string-blank-p own))) own)
                         ((listp held) (mapcar (lambda (n) (plist-get (nth n options) :text)) held))
                         ((and (integerp held) (>= held 0)) (plist-get (nth held options) :text)))))))

(defun horizon--make-course ()
  "Plan the course from the intake shown, then compose its lessons."
  (let* ((intake horizon--questions)
         (request (plist-get intake :request))
         (answers (horizon-author-answers-text (plist-get intake :questions) (horizon--intake-answers)))
         (scope (car (nth (or (horizon-ui-held "horizon-scope") 1) horizon-scopes)))
         (wishes (horizon-ui-held "horizon-wishes"))
         token)
    (puthash (plist-get intake :topic) answers (plist-get (horizon-state) :profile))
    (horizon-save)
    (setq token (horizon--wait (plist-get intake :topic)
                               "Your course is being planned. Then all of its lessons are composed, so that nothing waits while you learn: you can begin as soon as the first is ready, and are told when the whole course is there."
                               "the plan of a course"))
    (horizon-author-outline
     request answers scope wishes
     (lambda (course why)
       (let ((how (horizon--arrived token)))
         (if (null course)
             ;; The questions stay, to be sent again from the home view.
             (progn (horizon--back-home how)
                    (message "Horizon: the course could not be planned: %s" why))
           (setq horizon--questions nil
                 horizon--busy (cons (cons (plist-get course :id) "Composing the lessons…") horizon--busy))
           ;; What the course is for and where it leads, with its plan at
           ;; once; all its lessons are composed beside that, from now on.
           (horizon--write-introduction course nil how)
           ;; Its icon is drawn beside all that; until then it wears one of
           ;; the library.
           (horizon--draw-icon course)
           (horizon-author-rest (or (horizon-course (plist-get course :id)) course)))))
     (plist-get intake :material))))

;;;###autoload
(defun horizon-new-course (&optional request material)
  "Have a course made on REQUEST: what you want to learn, in your words.
MATERIAL is a text to build it on: a document, a region, the keys of a
package as they are in this Emacs."
  (interactive)
  (let* ((asked (null request))
         (request (or request (horizon-prompt-read "What do you want to learn? " nil t)))
         ;; What went along with the words (@file, @buffer, @region) is what it is built on.
         (material (or material (and asked (plist-get horizon-prompt-said :material))))
         (scope (and asked (plist-get horizon-prompt-said :scope)))
         (known (let (lines)
                  (maphash (lambda (topic answers) (push (format "On \"%s\":\n%s" topic answers) lines))
                           (plist-get (horizon-state) :profile))
                  (string-join (seq-take lines 3) "\n\n"))))
    (when (string-blank-p request) (user-error "Nothing to learn"))
    (let ((token (horizon--wait request
                              (if (and material (not (string-blank-p material)))
                                  (format "What you handed over is read, all %s characters of it; then come the questions, about what is in it."
                                          (horizon-indicator-count (length material)))
                                "Thinking about what to ask you…")
                              "the questions before a course")))
      (horizon-author-intake
       request known
       (lambda (intake why)
         (let ((how (horizon--arrived token)))
           (if (null intake)
               (progn (horizon--back-home how)
                      (message "Horizon: no questions came back: %s" why))
             (setq horizon--questions
                   (horizon--mix-probes
                    (plist-put (plist-put (plist-put intake :request request) :material material)
                               :scope scope)))
             ;; The questions are drawn where the wait was, also when the
             ;; learner is in another window or buffer by now: coming back,
             ;; they find the questions, not a wait that nothing ends.
             (if how (let ((horizon--in-place (eq how 'behind))) (horizon-resume-intake))
               (horizon--refresh-home))
             (unless (eq how 'here)
               (message "Horizon: the questions for \"%s\" are ready%s" request
                        (if how "" " (on the home view)"))))))
       material))))

;;;; The introduction of a course

(defvar horizon--introduction-writing nil
  "Which kind of introduction is being written for which course: (ID . KIND)s.")

(defun horizon--introduction-tree (course writing)
  "What COURSE is for and where it leads; WRITING: its words are on the way."
  (let* ((id (plist-get course :id))
         (written (when-let* ((tree (plist-get course :introduction)))
                    (horizon-introduction-checked tree)))
         (concepts (plist-get course :concepts))
         (edges (cl-loop for concept in concepts
                         append (cl-loop for need in (plist-get concept :needs)
                                         when (cl-find need concepts :key (lambda (c) (plist-get c :id))
                                                       :test #'equal)
                                         collect (list :from need :to (plist-get concept :id)))))
         (next (horizon-course-next-lesson course))
         (begun (> (car (horizon-course-progress course)) 0)))
    `(:type stack :id ,(concat "introduction-of-" id) :props (:gap 1)
      :children
      ((:type icon :id ,(concat "icon-of-" id)
        :props (,@(horizon-course-icon course) :size 64 :action (emit icons)))
       (:type heading :props (:text ,(plist-get course :title)))
       ,@(when (plist-get course :summary)
           `((:type text :props (:tone dim :text ,(plist-get course :summary)))))
       ,@(horizon--composing-nodes course)
       ,@(cond (written (list written))
               (writing
                (let ((kind (horizon-introduction-kind
                             (or (cdr (assoc id horizon--introduction-writing))
                                 (plist-get course :introduction-kind)
                                 (horizon-introduction-default-kind)))))
                  `((:type callout
                     :props (:tone note :title "The introduction is being written"
                             :text ,(format "As \"%s\": %s It appears here in about a minute. The plan of the course is below already."
                                            (plist-get kind :label)
                                            (let ((what (plist-get kind :what)))
                                              (if (eq (plist-get kind :name) 'own) "" what))))))))
               (t `((:type row :children
                     ((:type button
                       :props (:label "Have an introduction written" :action (emit write)
                               :info ,(format "As \"%s\": %s  Needs the model."
                                              (plist-get (horizon-introduction-kind
                                                          (horizon-introduction-default-kind))
                                                         :label)
                                              (plist-get (horizon-introduction-kind
                                                          (horizon-introduction-default-kind))
                                                         :what))))
                      (:type button
                       :props (:label "Choose how it begins…" :tone plain :action (emit kinds)
                               :info "Brief, practical, full theory, an article, a story, a paper: the library of beginnings")))))))
       ,@(horizon--introduction-switch course written)
       (:type divider :props (:label "The plan"))
       (:type heading :props (:level 2 :text "What you will be able to do"))
       ,@(cl-loop for unit in (plist-get course :units)
                  append
                  `((:type heading :props (:level 3 :text ,(plist-get unit :title)))
                    ,@(when (plist-get unit :summary)
                        `((:type text :props (:tone dim :text ,(plist-get unit :summary)))))
                    (:type terms
                     :props (:items ,(mapcar (lambda (lesson)
                                               (list :term (concat (if (horizon-lesson-done-p course lesson) "✓ " "")
                                                                   (plist-get lesson :title))
                                                     :meaning (or (plist-get lesson :objective) "")))
                                             (plist-get unit :lessons))))))
       ,@(when (and (cdr concepts) edges)
           `((:type heading :props (:level 2 :text "How its ideas build on each other"))
             (:type graph :id "introduction-concepts"
              :props (:value ,(plist-get (car concepts) :id)
                      :nodes ,(mapcar (lambda (concept)
                                        (list :id (plist-get concept :id) :label (plist-get concept :name)
                                              :info (or (plist-get concept :summary) "")))
                                      concepts)
                      :edges ,edges))))
       (:type row :children
        (,@(when next
             `((:type button
                :props (:label ,(format "%s: %s" (if begun "Go on" "Begin") (plist-get next :title))
                        :tone good :action (emit lesson ,id ,(plist-get next :id))))))
         (:type button :props (:label "All courses" :tone plain :action (emit home)))))))))

(defun horizon--introduction-show (course &optional writing keep)
  "Show the introduction of COURSE in the home buffer; see the tree for WRITING.
KEEP: it is there already and drawn again."
  (let ((id (plist-get course :id)))
    (horizon--show
     (horizon--introduction-tree course writing)
     (list :emit (lambda (name &rest arguments)
                   (pcase name
                     ('lesson (horizon-open-lesson (horizon-course (nth 0 arguments)) (nth 1 arguments)))
                     ('compose (horizon-compose-all (horizon-course id)))
                     ('write (horizon--write-introduction (horizon-course id) nil 'here))
                     ('anew (horizon--write-introduction
                             (horizon-course id)
                             (horizon-prompt-read "What should the introduction be like? ") 'here))
                     ('kinds (horizon-introduction-kinds (horizon-course id)))
                     ('icons (horizon-icons (horizon-course id)))
                     ('as (horizon-introduction-show-as (horizon-course id) (car arguments)))
                     ('read (horizon--open-reading (nth (car arguments)
                                                        (plist-get (horizon-course id) :reading))))
                     ('home (horizon))))
           :bar (lambda ()
                  (delq nil
                        (list (when-let* ((course (horizon-course id))
                                          (next (horizon-course-next-lesson course)))
                                (list "c" "begin the next lesson"
                                      (lambda () (interactive)
                                        (horizon-open-lesson course (plist-get next :id)))))
                              (list "q" "all courses" #'horizon))))
           :menu #'horizon-ask-menu)
     keep)
    (with-current-buffer horizon-home-buffer (setq-local horizon--home-shown nil))))

(defun horizon--introduction-switch (course shown)
  "Parts that lead to the other beginnings of COURSE.
The kinds that were written, and what was written to read at length.
SHOWN: an introduction is on screen, and can be written anew or otherwise."
  (let ((written (plist-get course :introductions))
        (now (plist-get course :introduction-kind))
        (reading (plist-get course :reading)))
    (append
     (when shown
       `((:type row :children
          (,@(mapcar (lambda (one)
                     (let ((kind (horizon-introduction-kind (plist-get one :kind))))
                       `(:type button
                         :props (:label ,(or (plist-get kind :label) (format "%s" (plist-get one :kind)))
                                 :tone ,(if (eq (plist-get one :kind) now) 'good 'plain)
                                 :action (emit as ,(plist-get one :kind))
                                 :info ,(concat (or (plist-get kind :what) "A beginning of your own")
                                                (if (eq (plist-get one :kind) now) "  Shown now."
                                                  "  Written already: shown at once, without the model."))))))
                     (and (cdr written) written))
           (:type button
            :props (:label "Write it anew" :tone plain :action (emit anew)
                    :info "The same kind again, as you say: shorter, more pictures, another example"))
           (:type button
            :props (:label "Begin another way…" :tone plain :action (emit kinds)
                    :info "Brief, practical, full theory, an article, a story, a paper: the library of beginnings"))))))
     (when reading
       `((:type row :children
          ,(cl-loop for one in reading for n from 0
                    collect `(:type button
                              :props (:label ,(format "%s %s" (if (plist-get one :pdf) "▤" "≡")
                                                      (plist-get one :title))
                                      :tone plain :action (emit read ,n)
                                      :info ,(format "To read at length (%s): opens beside"
                                                     (if (plist-get one :pdf) "PDF" "Org")))))))))))

(defun horizon-introduction-show-as (course kind)
  "Show the introduction of COURSE that was written as KIND; no model is needed."
  (when-let* ((one (cl-find kind (plist-get course :introductions)
                            :key (lambda (one) (plist-get one :kind)))))
    (setq course (plist-put course :introduction (plist-get one :tree)))
    (setq course (plist-put course :introduction-kind kind))
    (horizon-course-write course)
    (horizon--introduction-show (horizon-course (plist-get course :id)))))

(defun horizon--kinds-tree (course)
  "The library of beginnings as a view, for COURSE."
  (let* ((written (mapcar (lambda (one) (plist-get one :kind)) (plist-get course :introductions)))
         (now (plist-get course :introduction-kind))
         (usual (horizon-introduction-kind (horizon-introduction-default-kind))))
    `(:type stack :id ,(concat "kinds-of-" (plist-get course :id)) :props (:gap 1)
      :children
      ((:type heading :props (:text ,(format "How should \"%s\" begin?" (plist-get course :title))))
       (:type text
        :props (:tone dim
                :text ,(format "Each of these is a way of beginning, not a template: it is written for you and this course when you choose it, and stays in the course from then on. New courses begin with \"%s\"%s."
                               (plist-get usual :label)
                               (if (eq horizon-introduction-kind 'learned)
                                   ", until you have chosen another kind more often" ""))))
       (:type row :children
        ((:type button
          :props (:label "In my own words…" :action (emit own)
                  :info "Say how it should begin; no kind from the library"))
         (:type button
          :props (:label "One I have not had" :tone plain :action (emit surprise)
                  :info "A kind this course has not been begun with yet, picked for you"))
         (:type button :props (:label "Back" :tone plain :action (emit back)))))
       ,@(cl-loop
          for (group . title) in horizon-introduction-groups
          for kinds = (cl-remove-if-not (lambda (entry) (eq (nth 1 entry) group)) horizon-introduction-kinds)
          when kinds
          append
          `((:type heading :props (:level 2 :text ,title))
            ,@(mapcar
               (lambda (entry)
                 (let ((name (car entry)))
                   `(:type columns :props (:weights (2 5))
                     :children
                     ((:type button
                       :props (:label ,(concat (nth 2 entry) (if (memq name written) " ✓" ""))
                               :tone ,(cond ((eq name now) 'good) (t 'plain))
                               :action (emit kind ,name)
                               :info ,(cond ((eq name now) "Shown now; choose it to have it written anew")
                                            ((memq name written) "Written already: shown at once")
                                            ((plist-get (nthcdr 4 entry) :document)
                                             "Written by the model as something to read; opens beside")
                                            (t "Written by the model for you and this course"))))
                      (:type text :props (:tone dim :text ,(nth 3 entry)))))))
               kinds)))))))

(defun horizon-introduction-kinds (course)
  "Show the library of beginnings for COURSE.
There one chooses the way its introduction is written."
  (interactive (list (horizon--read-course "Begin which course another way: ")))
  (let ((id (plist-get course :id)))
    (horizon--show
     (horizon--kinds-tree course)
     (list :emit (lambda (name &rest arguments)
                   (let ((course (horizon-course id)))
                     (pcase name
                       ('kind (horizon-introduction-as course (car arguments)))
                       ('own (horizon-introduction-as
                              course 'own (horizon-prompt-read "How should it begin? ")))
                       ('surprise
                        (let ((left (cl-set-difference
                                     (horizon-introduction-kind-names)
                                     (mapcar (lambda (one) (plist-get one :kind))
                                             (plist-get course :introductions)))))
                          (if (null left) (message "Horizon: this course has been begun in every way there is")
                            (horizon-introduction-as course (nth (random (length left)) left)))))
                       ('back (horizon--introduction-show course)))))
           :bar (lambda () (list (list "q" "back" (lambda () (interactive)
                                                      (horizon--introduction-show (horizon-course id))))))
           :menu #'horizon-ask-menu))
    (with-current-buffer horizon-home-buffer (setq-local horizon--home-shown nil))))

;;;; The icon of a course

(defvar horizon--icon-drawing nil "The ids of the courses whose icon is being drawn.")

(defun horizon--icons-tree (course)
  "The icon of COURSE and what it could be instead, as a view."
  (let* ((id (plist-get course :id))
         (icon (horizon-course-icon course))
         (drawn (plist-get (plist-get course :icon) :frames))
         (drawing (member id horizon--icon-drawing)))
    `(:type stack :id ,(concat "icons-of-" id) :props (:gap 1)
      :children
      ((:type heading :props (:text ,(format "The icon of \"%s\"" (plist-get course :title))))
       (:type columns :props (:weights (1 6))
        :children
        ((:type icon :id "icon-now" :props (,@icon :size 96 :moving always))
         (:type stack
          :children
          ((:type text
            :props (:text ,(cond (drawing "An icon is being drawn for this course…")
                                 (drawn (format "Drawn for this course: %s."
                                                (or (plist-get icon :text) "an icon of its own")))
                                 ((plist-get course :icon)
                                  (format "From the library: %s." (plist-get icon :name)))
                                 (t (format "From the library, until one is drawn: %s."
                                            (plist-get icon :name))))))
           (:type text
            :props (:tone dim
                    :text "The course is known by it on the home view and over its introduction. It lies in the course file as text, a few lines of SVG, and takes its colours from your theme."))
           (:type row :children
            ((:type button
              :props (:label ,(if drawn "Have another drawn" "Have one drawn") :tone good :action (emit draw)
                      :info "The model draws an icon for this very topic"))
             (:type button
              :props (:label "Draw it my way…" :action (emit wish)
                      :info "Say what it should show or how it should look"))
             (:type button :props (:label "Back" :tone plain :action (emit back)))))))))
       (:type heading :props (:level 2 :text "Its colour"))
       (:type row :props (:gap 1)
        :children
        ,(mapcar (lambda (hue)
                   `(:type icon :id ,(format "hue-%d" hue)
                     :props (,@(plist-put (copy-sequence icon) :hue hue) :size 40 :action (emit hue ,hue)
                             :text ,(format "Colour %d of your theme%s" (1+ hue)
                                            (if (eql hue (plist-get icon :hue)) ", the one it has" "")))))
                 (number-sequence 0 5)))
       (:type heading :props (:level 2 :text "The library"))
       (:type text
        :props (:tone dim
                :text "Icons that come with Horizon, for a course that has none of its own or should have a plain one. A click gives it to the course; the mouse on it shows how it moves."))
       ,@(cl-loop for names on (horizon-icon-names) by (lambda (list) (nthcdr 5 list))
                  collect
                  `(:type row :props (:gap 1)
                    :children
                    ,(mapcar (lambda (name)
                               `(:type icon :id ,(concat "take-" name)
                                 :props (:name ,name :hue ,(plist-get icon :hue) :size 40
                                         :text ,name :label ,(format "%-11s" name)
                                         :marked ,(and (not drawn) (equal name (plist-get icon :name)) t)
                                         :action (emit take ,name))))
                             (cl-subseq names 0 (min 5 (length names))))))))))

(defun horizon--icons-shown-p (id)
  "Non-nil when the home buffer shows the icons of the course ID."
  (when-let* ((buffer (get-buffer horizon-home-buffer)))
    (equal (plist-get (buffer-local-value 'horizon-ui--tree buffer) :id) (concat "icons-of-" id))))

;;;###autoload
(defun horizon-icons (course)
  "Show the icon of COURSE, and what it could be instead.
There the model draws one for the topic, or one of the library is chosen."
  (interactive (list (horizon--read-course "The icon of which course: ")))
  (let ((id (plist-get course :id))
        (keep (horizon--icons-shown-p (plist-get course :id))))
    (cl-flet ((give (change)
                (let ((now (horizon-course id)))
                  (horizon-course-write (plist-put now :icon (funcall change (horizon-course-icon now))))
                  (horizon-icons (horizon-course id)))))
      (horizon--show
       (horizon--icons-tree course)
       (list :emit (lambda (name &rest arguments)
                     (pcase name
                       ('draw (horizon--draw-icon (horizon-course id)))
                       ('wish (horizon--draw-icon (horizon-course id)
                                                  (horizon-prompt-read "What should the icon show, or be like? ")))
                       ('take (give (lambda (icon) (list :name (car arguments) :hue (plist-get icon :hue)))))
                       ('hue (give (lambda (icon) (plist-put (copy-sequence icon) :hue (car arguments)))))
                       ('back (horizon))))
             :bar (lambda () (list (list "q" "back" #'horizon)))
             :menu #'horizon-ask-menu)
       keep))
    (with-current-buffer horizon-home-buffer (setq-local horizon--home-shown nil))))

(defun horizon--draw-icon (course &optional wish)
  "Have the icon of COURSE drawn by the model, following WISH if there is one.
What shows the course is drawn again when it is there."
  (let ((id (plist-get course :id)))
    (cl-flet ((again ()
                (let ((now (horizon-course id)))
                  (when now
                    (when (horizon--icons-shown-p id)
                      (let ((horizon--in-place (not (eq (current-buffer) (get-buffer horizon-home-buffer)))))
                        (horizon-icons now)))
                    (horizon--refresh-home)
                    (horizon--refresh-introduction now)))))
      (cl-pushnew id horizon--icon-drawing :test #'equal)
      (again)
      (horizon-author-icon
       course
       (lambda (now why)
         (setq horizon--icon-drawing (delete id horizon--icon-drawing))
         (again)
         (if now (message "Horizon: \"%s\" has its icon: %s" (plist-get now :title)
                          (or (plist-get (plist-get now :icon) :text) "drawn for it"))
           (message "Horizon: no icon could be drawn for \"%s\" (%s); it keeps the one it has"
                    (plist-get course :title) why)))
       wish))))

(defun horizon-introduction-as (course kind &optional wish)
  "Begin COURSE as KIND, a name from `horizon-introduction-kinds'.
A kind written before is shown at once, unless it is the one shown: then
it is written anew.  WISH is what the learner wants of it in their own
words; with the kind `own' it is all there is."
  (interactive
   (let* ((course (horizon--read-course "Begin which course another way: "))
          (names (mapcar (lambda (entry) (cons (format "%s: %s" (nth 2 entry) (nth 3 entry)) (car entry)))
                         horizon-introduction-kinds)))
     (list course (cdr (assoc (completing-read "Begin as: " names nil t) names)))))
  (let ((entry (horizon-introduction-kind kind))
        (written (cl-find kind (plist-get course :introductions)
                          :key (lambda (one) (plist-get one :kind)))))
    (cond ((and (eq kind 'own) (or (null wish) (string-blank-p wish))) (user-error "Nothing asked for"))
          ((and (null entry) (not (eq kind 'own))) (user-error "No such way to begin: %s" kind))
          ((plist-get entry :document)
           (horizon-introduction-chosen kind)
           ;; Back at the introduction: its link appears there when it is written.
           (horizon--introduction-show course)
           (horizon--write-reading course kind wish))
          ((and written (not wish) (not (eq kind (plist-get course :introduction-kind))))
           (horizon-introduction-chosen kind)
           (horizon-introduction-show-as course kind))
          (t (unless (eq kind 'own) (horizon-introduction-chosen kind))
             (horizon--write-introduction course wish 'here nil kind)))))

(defun horizon--open-reading (one)
  "Open ONE thing written to read: its PDF if there is one, else its Org file."
  (let ((file (cl-find-if (lambda (file) (and file (file-exists-p file)))
                          (list (plist-get one :pdf) (plist-get one :file)))))
    (if file (display-buffer (find-file-noselect file))
      (message "Horizon: that file is not there any more"))))

;; These are defined with the other things to read, further down.
(defvar horizon--material-system)
(defvar horizon--material-pdf)
(defvar horizon-material-directory)

(defvar horizon-pdf-function #'horizon--pdf
  "What sets an Org file as a PDF: called with the file and a function.
The function is called with the PDF's file, or nil and why.")

(defun horizon--pdf (org then)
  "Set the Org file ORG as a PDF beside it, in an Emacs of its own.
THEN is called with the PDF's file, or with nil and why."
  (let* ((pdf (concat (file-name-sans-extension org) ".pdf"))
         (log (generate-new-buffer " *horizon-pdf*")))
    (make-process
     :name "horizon-pdf" :buffer log :noquery t
     :command (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch" org
                    "--eval"
                    (prin1-to-string
                     '(progn (require 'ox-latex)
                             (setq org-latex-compiler "lualatex"
                                   org-export-with-toc nil
                                   org-confirm-babel-evaluate nil
                                   org-export-use-babel nil)
                             (org-latex-export-to-pdf))))
     :sentinel (lambda (process _event)
                 (unless (process-live-p process)
                   (let ((ok (and (file-exists-p pdf) (file-exists-p org)
                                  (> (file-attribute-size (file-attributes pdf)) 0)
                                  (file-newer-than-file-p pdf org))))
                     (when (buffer-live-p log) (kill-buffer log))
                     (funcall then (and ok pdf)
                              (and (not ok) "LaTeX did not make a PDF of it"))))))))

(defun horizon--set-pdf (org then)
  "Set the Org file ORG as a PDF by `horizon-pdf-function'; THEN as there.
It is noted as work under way, so that what shows what is being made shows
this too: LaTeX takes its time, and nothing else says so."
  (let ((work (horizon-author-work-began "the PDF of what was written")))
    (funcall horizon-pdf-function org
             (lambda (pdf &optional why)
               (horizon-author-work-ended work (and pdf t) why)
               (funcall then pdf why)))))

(defun horizon--write-reading (course kind &optional wish)
  "Have something written to read at length for COURSE, of the KIND named.
It becomes an Org file of the learner's, set as a PDF where the kind asks
for one, and is listed with the course's introduction from then on."
  (let* ((entry (horizon-introduction-kind kind))
         (id (plist-get course :id)))
    (horizon-author-send
             (concat (format "Write for me, as the beginning of a course: %s.\n%s\n\n"
                             (plist-get entry :label) (plist-get entry :brief))
                     (horizon-author--introduction-prompt course wish))
             ;; What is set as a PDF is written for one.
             (if (eq (plist-get entry :document) 'pdf)
                 (concat horizon--material-system horizon--material-pdf)
               horizon--material-system)
             (lambda (text why)
               (if (not (and (stringp text) (not (string-blank-p text))))
                   (message "Horizon: nothing was written: %s" (or why "no answer"))
                 (let* ((text (string-trim text))
                        (text (if (string-match "\\````[a-z]*\n\\(\\(?:.\\|\n\\)*\\)\n```\\'" text)
                                  (match-string 1 text)
                                text))
                        (title (if (string-match "^#\\+title:[ \t]*\\(.+\\)$" text) (match-string 1 text)
                                 (format "%s: %s" (plist-get entry :label) (plist-get course :title))))
                        (text (if (string-match-p "\\`#\\+title:" text) text
                                (format "#+title: %s\n\n%s" (horizon--one-line title) text)))
                        (file (horizon--material-file title))
                        (coding-system-for-write 'utf-8-unix)
                        (one (list :kind kind :title (horizon--one-line title) :file file)))
                   (make-directory horizon-material-directory t)
                   (with-temp-file file (insert text "\n"))
                   (horizon-log :what 'material :title title :chars (length text) :as kind :course id)
                   (cl-flet ((keep (one)
                               (let* ((file (horizon-course-file course))
                                      (now (progn (remhash file horizon--course-cache)
                                                  (if (file-exists-p file) (horizon-course-read file) course))))
                                 (setq now (plist-put now :reading
                                                      (append (cl-remove (plist-get one :file)
                                                                         (plist-get now :reading)
                                                                         :key (lambda (other) (plist-get other :file))
                                                                         :test #'equal)
                                                              (list one))))
                                 (horizon-course-write now)
                                 (horizon--refresh-introduction (horizon-course id)))))
                     (keep one)
                     (if (not (eq (plist-get entry :document) 'pdf))
                         (progn (horizon--open-reading one)
                                (message "Horizon: written: %s" title))
                       (message "Horizon: written: %s; it is being set as a PDF" title)
                       (horizon--set-pdf file
                                (lambda (pdf why)
                                  (let ((one (if pdf (append one (list :pdf pdf)) one)))
                                    (when pdf (keep one))
                                    (horizon--open-reading one)
                                    (message (if pdf "Horizon: the PDF is there: %s"
                                               "Horizon: no PDF (%s); the Org file is open instead")
                                             (or pdf why)))))))))))
    (message "Horizon: \"%s\" is being written; it opens beside when it is there"
             (plist-get entry :label))))

(defun horizon--write-introduction (course wish how &optional then kind)
  "Have the introduction of COURSE written, following WISH if there is one.
HOW says where the learner is, as `horizon--arrived' does: `here' or
`behind' shows the plan at once and the words when they are there; nil
shows nothing.  THEN is called with the course afterwards, written or not.
KIND is the way it is to begin, a name; see `horizon-author-introduction'."
  (let ((id (plist-get course :id)) token)
    (setf (alist-get id horizon--introduction-writing nil nil #'equal) kind)
    (when how
      (let ((horizon--in-place (eq how 'behind)))
        (horizon--introduction-show (plist-put (copy-sequence course) :introduction nil) t))
      (setq token (list 'introduction id))
      (with-current-buffer horizon-home-buffer (setq-local horizon--waiting token)))
    (horizon-author-introduction
     course
     (lambda (now why)
       (setf (alist-get id horizon--introduction-writing nil 'remove #'equal) nil)
       (let ((there (and token (horizon--arrived token))))
         (when there
           (let ((horizon--in-place (eq there 'behind)))
             (horizon--introduction-show (or now (horizon-course id)) nil t)))
         (cond ((null now) (message "Horizon: the introduction could not be written: %s" why))
               ((eq there 'here) (message "Horizon: the introduction is there")))
         (when then (funcall then (or now (horizon-course id) course)))))
     wish kind)))

;;;###autoload
(defun horizon-introduction (course)
  "Show what COURSE is for and where it leads: its introduction and its plan."
  (interactive (list (horizon--read-course "Introduction of: ")))
  (horizon--introduction-show course))

(defun horizon-resume-intake ()
  "Show the questions of the course that was last asked for."
  (interactive)
  (unless horizon--questions (user-error "No questions are waiting"))
  (horizon--show (horizon--intake-tree horizon--questions)
                 (list :emit (lambda (name &rest _) (when (eq name 'make) (horizon--make-course)))
                       :bar (lambda () (list (list "q" "leave" #'horizon)))))
  (with-current-buffer horizon-home-buffer (setq-local horizon--home-shown nil)))

(defun horizon--read-course (prompt)
  "Ask with PROMPT for one of the learner's courses."
  (let ((titles (mapcar (lambda (course) (cons (plist-get course :title) course)) (horizon-courses))))
    (unless titles (user-error "There is no course yet"))
    (cdr (assoc (completing-read prompt titles nil t) titles))))

(defun horizon--read-export-file (course)
  ;; A directory is an answer too: the file is then named after the course.
  (read-file-name (format "Write the course to (a directory, or a file; %s.org): " (plist-get course :id))
                  nil (concat (plist-get course :id) ".org")))

(defun horizon-export-course (course file)
  "Write COURSE to FILE for someone else.
The lessons go, as composed; what you said about yourself, your wishes,
what you asked, and your progress stay here."
  (interactive (let ((course (horizon--read-course "Course to give away: ")))
                 (list course (horizon--read-export-file course))))
  (when (file-directory-p file)
    (setq file (expand-file-name (concat (plist-get course :id) ".org") file)))
  (let* ((material (plist-get course :material))
         (with (and material
                    (y-or-n-p (format "The course was built on material of yours (%d characters).  Give that away too? "
                                      (length (format "%s" material)))))))
    (horizon-course-export course file with)
    (message "Written to %s: the lessons, without your answers, questions and progress%s"
             (abbreviate-file-name file)
             (cond ((not material) "") (with ", with the material") (t ", without the material")))))

(defun horizon--show-lisp (bringing)
  "Show the Emacs Lisp of a course: BRINGING is what `horizon-course-lisp' gave."
  (with-current-buffer (get-buffer-create "*horizon-import*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (dolist (entry bringing)
        (insert (format ";;;; Lesson: %s\n\n" (car entry)))
        (dolist (text (cdr entry)) (insert text "\n\n")))
      (emacs-lisp-mode)
      (setq buffer-read-only t)
      (goto-char (point-min)))
    (display-buffer (current-buffer))))

(defun horizon-import-course (file &optional lisp)
  "Take the course in FILE in among your own; it begins without progress.
A course may bring Emacs Lisp, which runs in this Emacs when such a
lesson opens: then you are asked, and can look at it first.  LISP
answers that beforehand: `with' or `without'."
  (interactive "fCourse file: ")
  (let* ((bringing (horizon-course-lisp
                    (with-temp-buffer (insert-file-contents file) (horizon-course-parse (buffer-string)))))
         (choice (cond ((null bringing) 'with) (lisp)))
         (pieces (apply #'+ (mapcar (lambda (entry) (length (cdr entry))) bringing))))
    (while (not choice)
      (pcase (car (read-multiple-choice
                   (format "This course brings Emacs Lisp (%s in %s), which would run in this Emacs.  Take it in?"
                           (if (= pieces 1) "one piece" (format "%d pieces" pieces))
                           (if (cdr bringing) (format "%d lessons" (length bringing)) "one lesson"))
                   '((?y "with it" "The lessons as they were made.")
                     (?l "look first" "Show all the Emacs Lisp it brings, then ask again.")
                     (?w "without" "Those lessons come empty and are composed anew here.")
                     (?q "not at all" "Leave the file alone."))))
        (?y (setq choice 'with))
        (?w (setq choice 'without))
        (?l (horizon--show-lisp bringing))
        (_ (user-error "Nothing was taken in"))))
    (let ((course (horizon-course-import file (eq choice 'without))))
      ;; What was shown to look at goes, with the window made for it.
      (when (get-buffer "*horizon-import*") (quit-windows-on "*horizon-import*" t))
      (when (called-interactively-p 'any) (horizon))
      (message "Taken in: %s%s" (plist-get course :title)
               (if (and bringing (eq choice 'without))
                   (if (cdr bringing)
                       (format "; %d lessons are composed anew when you open them" (length bringing))
                     "; one lesson is composed anew when you open it")
                 ""))
      course)))

;;;; Something to read

(defcustom horizon-material-directory
  (expand-file-name "horizon/material/" (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "Where what was written to read is kept: one Org file each."
  :type 'directory :group 'horizon)

(defconst horizon--material-system
  "You write study material for one learner, as an Org document they keep and read in Emacs without you: what they ask for, be it an article, a cheat sheet, a worked example, a set of code snippets, a glossary, a reading list, a plan. Write it for this learner: at their level, with what they said about themselves in mind, in the language they asked in. As long as the thing needs and no longer; a cheat sheet fits a screen or two.

Org, not Markdown: the first line is `#+title: …`; headings with stars; tables with bars; code in `#+begin_src LANGUAGE` blocks; lists with dashes; =verbatim= and ~code~ for keys and names; no bold for emphasis in running text. Say nothing you are not sure of; where the learner should check something on their own machine, say how. Return ONLY the document: no words before or after it, no fences around it."
  "What the model is told when it writes something to read.")

(defconst horizon--material-pdf
  "\n\nThis document is set as a PDF with LaTeX by itself as soon as you are done, and the PDF is what the learner opens: write nothing about how to export it or how to make the PDF, and no section that is left out of the export. Write for the page: a title, sections, tables where they say it shorter. Mathematical signs only inside formulas, as LaTeX commands between \\( and \\); in code blocks only ASCII characters (-> and forall, not arrows and signs), since the font of the code has no others."
  "What the model is told in addition when what it writes is set as a PDF.")

(defun horizon--asks-for-pdf-p (wish)
  "Non-nil if WISH asks for what is written to be a PDF: \"as a PDF\".
The word alone is not enough: a cheat sheet on reading PDF files is no PDF."
  (let ((case-fold-search t))
    (string-match-p "\\b\\(?:as\\|als\\|in\\|into\\|to\\)\\(?: an?\\| eine?[mns]?\\)? pdf\\b" wish)))

(defvar horizon-session)

(defun horizon--material-about ()
  "What is known about where the learner is, for something to read: words or nil."
  (when-let* ((session (and (boundp 'horizon-session) horizon-session))
              (course (plist-get session :course)))
    (string-join
     (delq nil
           (list (format "They are in the course \"%s\"%s." (plist-get course :title)
                         (if-let* ((topic (plist-get course :topic))) (format " (topic: %s)" topic) ""))
                 (when-let* ((lesson (plist-get session :lesson)))
                   (format "The lesson: %s. %s" (plist-get lesson :title) (or (plist-get lesson :objective) "")))
                 (when-let* ((profile (plist-get course :profile)))
                   (format "About the learner: %s" profile))))
     "\n")))

(defun horizon--material-file (title)
  (let* ((base (horizon-slug title)) (name base) (n 1))
    (while (file-exists-p (expand-file-name (concat name ".org") horizon-material-directory))
      (setq name (format "%s-%d" base (cl-incf n))))
    (expand-file-name (concat name ".org") horizon-material-directory)))

;;;###autoload
(defun horizon-write-material (wish &optional about pdf)
  "Have something to read written, as you ask for it in WISH.
An article, a cheat sheet, snippets, a worked example, a glossary: say
what, and on what.  It is an Org file of yours from then on, there
without a model.  In a lesson it is written for that lesson unless you
say otherwise; ABOUT is what is told about where you are.
With PDF non-nil, or when WISH asks for one (\"as a PDF\", or @pdf in the
prompt), it is set as a PDF with LaTeX when it is written, and the PDF is
what opens."
  (interactive (let ((wish (horizon-prompt-read "Something to read (what, on what; @pdf for a PDF): ")))
                 (list wish nil (plist-get horizon-prompt-said :pdf))))
  (when (string-blank-p wish) (user-error "Nothing asked for"))
  (let ((about (or about (horizon--material-about)))
        (wishes (horizon-pref :wishes))
        (pdf (or pdf (horizon--asks-for-pdf-p wish))))
    (horizon-author-send
             (string-join (delq nil (list (concat "Write for me: " wish)
                                          about
                                          (and wishes (format "How I learn best: %s" wishes))))
                          "\n\n")
             (if pdf (concat horizon--material-system horizon--material-pdf) horizon--material-system)
             (lambda (text why)
               (if (not (and (stringp text) (not (string-blank-p text))))
                   (message "Horizon: nothing was written: %s" (or why "no answer"))
                 (let* ((text (string-trim text))
                        ;; A fence around the whole of it is not part of it.
                        (text (if (string-match "\\````[a-z]*\n\\(\\(?:.\\|\n\\)*\\)\n```\\'" text)
                                  (match-string 1 text)
                                text))
                        (title (if (string-match "^#\\+title:[ \t]*\\(.+\\)$" text) (match-string 1 text) wish))
                        (text (if (string-match-p "\\`#\\+title:" text) text
                                (format "#+title: %s\n\n%s" (horizon--one-line wish) text)))
                        (file (horizon--material-file title))
                        (coding-system-for-write 'utf-8-unix))
                   (make-directory horizon-material-directory t)
                   (with-temp-file file (insert text "\n"))
                   (horizon-log :what 'material :title title :chars (length text) :pdf (and pdf t))
                   (if (not pdf)
                       (progn (display-buffer (find-file-noselect file))
                              (message "Horizon: written: %s (%s)" title (abbreviate-file-name file)))
                     (message "Horizon: written: %s; it is being set as a PDF" title)
                     (horizon--set-pdf
                      file
                      (lambda (made why)
                        ;; No PDF: what was written is there all the same.
                        (display-buffer (find-file-noselect (or made file)))
                        (message (if made "Horizon: the PDF is there: %s"
                                   "Horizon: no PDF (%s); the Org file is open instead")
                                 (if made (abbreviate-file-name made) why)))))))))
    (message (if pdf "Horizon: it is being written, then set as a PDF; it opens beside when it is there"
               "Horizon: it is being written; it opens beside when it is there"))))

;;;###autoload
(defun horizon-open-material ()
  "Open one of the things written for you to read."
  (interactive)
  (let ((files (and (file-directory-p horizon-material-directory)
                    (directory-files horizon-material-directory nil "\\.org\\'"))))
    (unless files (user-error "Nothing was written yet; ask with `horizon-write-material'"))
    (find-file (expand-file-name (completing-read "Read: " files nil t) horizon-material-directory))))

;;;###autoload
(defun horizon-review ()
  "Repeat what is due."
  (interactive)
  (horizon-session-review))

;;;###autoload
(defun horizon-want (topic)
  "Note TOPIC as something to learn later; it waits on the home view."
  (interactive "sLearn later: ")
  (let ((state (horizon-state)))
    (setq horizon--state (plist-put state :todo (cl-adjoin topic (plist-get state :todo) :test #'equal)))
    (horizon-save)
    (message "Noted: %s" topic)))

(provide 'horizon)
;;; horizon.el ends here
