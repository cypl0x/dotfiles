;;; horizon-session.el --- Working through a lesson or a review -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A *session* shows the steps of a lesson one screen at a time, or the
;; exercises that are due for review.  It does not know what a step looks
;; like: a step is a tree of parts, and the exercises in it report their
;; own credit.  The session only keeps the order:
;;
;; - A step is done when its exercises are checked; then `c' (or RET) goes
;;   on.  A step with a miss comes back a few steps later, once.
;; - Only the first try at an exercise counts for what the learner knows.
;; - While an exercise waits unanswered, its hints appear by themselves
;;   after a while, stage by stage (`horizon-hint-delays').
;; - At the end every exercise becomes or updates a memory, scheduled for
;;   review by `horizon-fsrs', and the learner is asked how the lesson's
;;   shape suited them, which later lessons are composed by.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui-view)
(require 'horizon-ui-parts)
(require 'horizon-ui-figure)
(require 'horizon-ui-web)
(require 'horizon-ui-exercise)
(require 'horizon-learner)
(require 'horizon-course)

(declare-function evil-make-overriding-map "ext:evil-core")
(declare-function evil-set-initial-state "ext:evil-core")
(declare-function horizon-ask "horizon-ask")
(autoload 'horizon-prompt-read "horizon-prompt")
(declare-function horizon-ask-menu "horizon-ask")
(defvar evil-snipe-disabled-modes)

(defcustom horizon-hint-delays '(45 100)
  "After how many seconds without an answer the hints of an exercise appear.
The first number is for the first hint, the second for the next, and so
on.  Nil: hints come only when asked for."
  :type '(repeat number) :group 'horizon)

(defcustom horizon-gamification 'minimal
  "How much of a game Horizon is.
`off': nothing is counted for show.  `minimal': points and a level, shown
quietly.  `full': also the days in a row and what was reached."
  :type '(choice (const off) (const minimal) (const full)) :group 'horizon)

(defvar horizon-home-function nil "Called with no argument to show the home view.")
(defvar horizon-anew-function nil
  "Called with a course, a lesson and a wish to have the lesson composed anew.")

(defvar horizon-next-lesson-function nil
  "Called with a course to go on with its next lesson, which may have to be made.")

(defvar-local horizon-session nil
  "The session of this buffer, a plist: :kind (`lesson' or `review'),
:course, :lesson, :queue (the entries still to show, the first being
shown), :shown (how many were shown), :total, :firsts (a table of an
exercise's key to its first credit), :misses (a table of an entry's key to
how often it came back), :started, :changed (when something was last
done), :timer.")

(defun horizon-session--get (key) (plist-get horizon-session key))
(defun horizon-session--set (key value) (setq horizon-session (plist-put horizon-session key value)))
(defun horizon-session--entry () (car (horizon-session--get :queue)))

;;;; What is shown

(defun horizon-session-step-done-p ()
  "Non-nil when every exercise of the step shown was checked."
  (let ((tree (plist-get (horizon-session--entry) :tree)))
    (cl-every (lambda (node) (horizon-ui-exercise-checked-p (horizon-ui-id node)))
              (horizon-ui-exercises tree))))

(defun horizon-session--open-exercise ()
  "The first exercise of the step shown that is not checked, or nil."
  (cl-find-if-not (lambda (node) (horizon-ui-exercise-checked-p (horizon-ui-id node)))
                  (horizon-ui-exercises (plist-get (horizon-session--entry) :tree))))

(defun horizon-session--wrap (entry)
  "The tree shown for ENTRY: the step, and what leads on from it."
  (let* ((shown (horizon-session--get :shown))
         (total (max shown (horizon-session--get :total))))
    `(:type stack :id "horizon-step" :props (:gap 1)
      :children
      ((:type progress :id "horizon-progress"
        :props (:label ,(format "%d of %d%s" shown total (if (plist-get entry :again) "  ·  once more" ""))
                :value ,(1- shown) :max ,total))
       ,(plist-get entry :tree)
       (:type button :id "horizon-continue"
        :props (:when (:lisp (horizon-session-step-done-p))
                :label ,(if (cdr (horizon-session--get :queue)) "Continue" "Finish")
                :action (emit continue) :tone good
                :info "Go on to the next step"))))))

(defun horizon-session--show ()
  "Show the entry that is first in the queue, or the end."
  (horizon-session--cancel-timer)
  (if-let* ((entry (horizon-session--entry)))
      (progn
        (clrhash horizon-ui--values)
        ;; A step that comes once more is mixed anew.
        (setq horizon-ui-salt (horizon-session--get :shown))
        (horizon-session--set :changed (float-time))
        (horizon-session--set :step-started (float-time))
        (horizon-ui-set-tree (horizon-session--wrap entry))
        (goto-char (point-min))
        (when-let* ((window (get-buffer-window (current-buffer)))) (set-window-start window (point-min)))
        ;; The keyboard starts on what there is to do, when that is in
        ;; sight.  A step is read from its top: where the first thing to
        ;; do is further down, the keyboard waits for the first key.
        (setq horizon-ui--focus nil)
        (horizon-ui--step 1 t)
        (when (equal (car horizon-ui--focus) "horizon-progress") (horizon-ui--step 1 t))
        (when-let* ((window (get-buffer-window (current-buffer)))
                    ((> (count-lines (point-min) (point)) (- (window-body-height window) 5))))
          (setq horizon-ui--focus nil)
          (horizon-ui--show-focus)
          (horizon-ui--set-header)
          (goto-char (point-min))
          (set-window-start window (point-min))
          (message nil))
        (horizon-session--arm-timer))
    (horizon-session--finish)))

;;;; Hints that come by themselves

(defun horizon-session--cancel-timer ()
  (when-let* ((timer (horizon-session--get :timer)))
    (cancel-timer timer)
    (horizon-session--set :timer nil)))

(defun horizon-session--arm-timer ()
  "Let the next hint of the open exercise appear after its delay."
  (horizon-session--cancel-timer)
  (when-let* ((node (horizon-session--open-exercise))
              (id (horizon-ui-id node))
              (stage (or (horizon-ui-held (format "%s/hints" id)) 0))
              ((< stage (length (horizon-ui-prop node :hints))))
              (delay (nth stage (horizon-pref :hint-delays horizon-hint-delays))))
    (let ((buffer (current-buffer)) (entry (horizon-session--entry)))
      (horizon-session--set
       :timer (run-with-timer
               delay nil
               (lambda ()
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (when (and (eq entry (horizon-session--entry))
                                (get-buffer-window buffer)
                                (not (horizon-ui-exercise-checked-p id))
                                (not (minibufferp (window-buffer (selected-window)))))
                       (save-selected-window
                         (horizon-ui-run (list 'hint id))))))))))))

;;;; What the view tells the session

(defun horizon-session--exercise-key (entry node)
  (format "%s/%s" (plist-get entry :key) (horizon-ui-id node)))

(defun horizon-session--graded (node credit)
  "Note that the exercise NODE was checked with CREDIT."
  (let* ((entry (horizon-session--entry))
         (key (or (plist-get entry :memory) (horizon-session--exercise-key entry node)))
         (firsts (horizon-session--get :firsts))
         (first (not (gethash key firsts))))
    ;; With energy counted, a miss at the first try in a lesson costs one.
    (when (and first (< credit 1) (horizon-energy-on-p) (eq (horizon-session--get :kind) 'lesson))
      (horizon-energy-add -1))
    (when first
      (puthash key (list :credit credit :node node :entry entry
                         :grade (and (eq (horizon-ui-type node) 'recall) (horizon-ui-held (horizon-ui-id node))))
               firsts))
    (horizon-log :what 'answer :kind (horizon-session--get :kind)
                 :course (plist-get (horizon-session--get :course) :id)
                 :lesson (plist-get (horizon-session--get :lesson) :id)
                 :exercise key :part (horizon-ui-type node)
                 :concept (horizon-ui-prop node :concept)
                 :credit credit :first first
                 :hints (or (horizon-ui-held (format "%s/hints" (horizon-ui-id node))) 0)
                 :seconds (round (- (float-time) (or (horizon-session--get :step-started) (float-time)))))
    ;; A miss comes back once, a few steps on.
    (when (and (< credit 1) (not (plist-get entry :again)))
      (let* ((queue (horizon-session--get :queue))
             (again (plist-put (copy-sequence entry) :again t))
             (at (min 3 (1- (length queue)))))
        (horizon-session--set :queue (append (cl-subseq queue 0 (1+ at)) (list again) (nthcdr (1+ at) queue)))
        (horizon-session--set :total (1+ (horizon-session--get :total)))))
    ;; The keyboard goes where the learner goes on: to the next exercise
    ;; of the step, or to the way out of it.
    (setq horizon-ui--focus
          (if (horizon-session-step-done-p) (list "horizon-continue")
            (if-let* ((next (horizon-session--open-exercise))) (list (horizon-ui-id next))
              horizon-ui--focus)))))

(defun horizon-session--changed ()
  (horizon-session--set :changed (float-time))
  (horizon-session--arm-timer))

(defun horizon-session-continue ()
  "Go on: check the answer that waits, or show the next step."
  (interactive)
  (cond ((null (horizon-session--entry)) (horizon-session--emit 'home))
        ((horizon-session-step-done-p)
         (horizon-session--set :queue (cdr (horizon-session--get :queue)))
         (horizon-session--set :shown (1+ (horizon-session--get :shown)))
         (horizon-session--show))
        (t (let* ((node (horizon-session--open-exercise))
                  (part (horizon-ui-part (horizon-ui-type node)))
                  (value (horizon-ui-held (horizon-ui-id node))))
             (if (funcall (or (plist-get part :ready) (lambda (_node value) value)) node value)
                 (horizon-ui-run (list 'check (horizon-ui-id node)))
               (unless (horizon-ui-within-p horizon-ui--focus (horizon-ui-id node))
                 (setq horizon-ui--focus (list (horizon-ui-id node)))
                 (horizon-ui--show-focus))
               (message "Answer first; H shows a hint, S skips the step"))))))

(defun horizon-session-skip ()
  "Leave the step shown; its open exercises count as missed."
  (interactive)
  (dolist (node (horizon-ui-exercises (plist-get (horizon-session--entry) :tree)))
    (unless (horizon-ui-exercise-checked-p (horizon-ui-id node))
      (horizon-ui-hold (format "%s/checked" (horizon-ui-id node)) t)
      (horizon-ui-hold (format "%s/credit" (horizon-ui-id node)) 0.0)
      (horizon-session--graded node 0.0)))
  (horizon-session-continue))

(defun horizon-session-hint ()
  "Show the next hint of the exercise that waits."
  (interactive)
  (if-let* ((node (horizon-session--open-exercise))
            ((horizon-ui-prop node :hints)))
      (horizon-ui-run (list 'hint (horizon-ui-id node)))
    (message "No hint here")))

(defun horizon-session-leave ()
  "Leave the session; a lesson is taken up again where it was left."
  (interactive)
  (horizon-session--cancel-timer)
  (when (and (eq (horizon-session--get :kind) 'lesson) (horizon-session--entry))
    (horizon-set-pref :resume (list (horizon-lesson-key (horizon-session--get :course)
                                                        (horizon-session--get :lesson))
                                    (plist-get (horizon-session--entry) :index))))
  (if horizon-home-function (funcall horizon-home-function) (quit-window)))

(defun horizon-session--emit (name &rest arguments)
  (pcase name
    ('continue (horizon-session-continue))
    ('home (horizon-session--cancel-timer)
           (if horizon-home-function (funcall horizon-home-function) (quit-window)))
    ('next-lesson (when horizon-next-lesson-function
                    (funcall horizon-next-lesson-function (horizon-session--get :course))))
    ('again (horizon-session-start (horizon-session--get :course) (horizon-session--get :lesson)))
    ('anew (horizon-session-anew (car arguments)))
    ('liked (let ((lesson (horizon-session--get :lesson)) (course (horizon-session--get :course)))
              (puthash (horizon-lesson-key course lesson)
                       (list :liked (car arguments) :scheme (plist-get lesson :scheme)
                             :shape (horizon-lesson-shape lesson))
                       (plist-get (horizon-state) :schemes))
              (horizon-save)))
    (_ (when-let* ((more (horizon-session--get :emit))) (apply more name arguments)))))

;;;; The end

(defun horizon-session--due-words (memory)
  (let ((days (/ (- (or (plist-get memory :due) 0) (float-time)) 86400.0)))
    (cond ((< days 0.04) "again today") ((< days 1.5) "tomorrow")
          (t (format "in %d days" (round days))))))

(defun horizon-session--concept-name (id course)
  "What the concept ID is called in the course named COURSE.
Where the course does not say, the short name itself in plain words."
  (or (plist-get (cl-find id (plist-get (and course (horizon-course course)) :concepts)
                          :key (lambda (concept) (plist-get concept :id)) :test #'equal)
                 :name)
      (let ((words (replace-regexp-in-string "-" " " (format "%s" id))))
        (if (string-empty-p words) words
          (concat (upcase (substring words 0 1)) (substring words 1))))))

(defun horizon-session--finish ()
  "Write down what the session showed, and show how it went."
  (let* ((course (horizon-session--get :course)) (lesson (horizon-session--get :lesson))
         (kind (horizon-session--get :kind))
         (firsts (horizon-session--get :firsts))
         (now (float-time)) (right 0) (count 0) concepts rows (points 0))
    (maphash
     (lambda (key first)
       (let* ((node (plist-get first :node)) (credit (plist-get first :credit))
              (entry (plist-get first :entry))
              (grade (or (plist-get first :grade) (horizon-grade-of-credit credit)))
              (concept (horizon-ui-prop node :concept)))
         (cl-incf count)
         (when (>= credit 1) (cl-incf right))
         (horizon-memory-add key :concept concept :course (plist-get entry :course)
                             :lesson (plist-get entry :lesson) :step (plist-get entry :index)
                             :exercise (horizon-ui-id node))
         (let ((memory (horizon-memory-review key grade now)))
           (when concept
             (unless (assoc concept concepts)
               (push (list concept (horizon-session--due-words memory) (plist-get entry :course))
                     concepts))))
         (cl-incf points (horizon-award (format "%s@%s" key (horizon-day)) (if (>= credit 1) 10 4)))))
     firsts)
    ;; A review gives energy back at once.
    (when (and (eq kind 'review) (> count 0) (horizon-energy-on-p)) (horizon-energy-add 1))
    (when (eq kind 'lesson)
      (puthash (horizon-lesson-key course lesson) now (plist-get (horizon-state) :lessons))
      (cl-incf points (horizon-award (concat "lesson:" (horizon-lesson-key course lesson)) 20))
      (horizon-set-pref :resume nil))
    (horizon-log :what kind :course (plist-get course :id) :lesson (plist-get lesson :id)
                 :exercises count :right right
                 :seconds (round (- now (or (horizon-session--get :started) now))))
    (horizon-save)
    (setq rows (mapcar (lambda (concept)
                         (list (horizon-session--concept-name (car concept) (nth 2 concept))
                               (nth 1 concept)))
                       (nreverse concepts)))
    (let* ((minutes (/ (- now (or (horizon-session--get :started) now)) 60.0))
           (next (and (eq kind 'lesson) (horizon-course-next-lesson course)))
           (level (horizon-level (or (plist-get (horizon-state) :xp) 0))))
      (horizon-ui-set-tree
       `(:type stack :props (:gap 1)
         :children
         ((:type heading :props (:text ,(if (eq kind 'review) "Review done"
                                          (format "Done: %s" (plist-get lesson :title)))))
          ,@(when (and (eq kind 'lesson) (plist-get lesson :objective))
              `((:type text :props (:tone dim :text ,(plist-get lesson :objective)))))
          (:type row :children
           ((:type stat :props (:label "Right at the first try" :value ,(format "%d of %d" right count)))
            (:type stat :props (:label "Time" :value ,(if (< minutes 1) "under a minute"
                                                        (format "%d min" (round minutes)))))
            ,@(unless (eq horizon-gamification 'off)
                `((:type stat :props (:label "Points" :value ,(format "+%d" points)
                                      :note ,(format "level %d" (car level))))))))
          ,@(when rows
              `((:type heading :props (:level 2 :text "What comes back, and when"))
                (:type table :props (:columns ("Concept" "Review") :rows ,rows))))
          ,@(when (eq kind 'lesson)
              `((:type choice :id "horizon-liked"
                 :props (:label "How did the way this lesson went suit you?"
                         :options ("More like this" "It was fine" "Not my way of learning")
                         :value 1))
                (:type text :props (:tone dim :text "Later lessons are shaped by what you say here."))))
          (:type row :children
           (,@(when next
                `((:type button :props (:label ,(format "Next: %s" (plist-get next :title))
                                        :action (emit next-lesson) :tone good))))
            ,@(when (eq kind 'lesson)
                `((:type button :props (:label "Once more" :action (emit again)))))
            (:type button :props (:label "Home" :action (emit home)))))
          ,@(when (and (eq kind 'lesson) horizon-anew-function)
              `((:type text :props (:tone dim :text "Too hard, too easy, or not your way? Have this lesson composed anew:"))
                (:type row :children
                 ((:type button :props (:label "Easier" :action (emit anew easier)
                                        :info "Smaller steps, more worked examples; takes a minute or two"))
                  (:type button :props (:label "Harder" :action (emit anew harder)
                                        :info "Less guidance, questions that need more thought"))
                  (:type button :props (:label "Differently…" :action (emit anew nil)
                                        :info "Say in your words how this lesson should be"))))))))))
    (goto-char (point-min))
    (setq horizon-ui--focus nil)))

;;;; Starting

(defvar horizon-session-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map horizon-ui-view-mode-map)
    (define-key map (kbd "c") #'horizon-session-continue)
    (define-key map (kbd "H") #'horizon-session-hint)
    (define-key map (kbd "S") #'horizon-session-skip)
    (define-key map (kbd "q") #'horizon-session-leave)
    (define-key map (kbd "a") #'horizon-ask)
    (define-key map (kbd "R") #'horizon-session-anew)
    map)
  "Keys of a session.")

(define-derived-mode horizon-session-mode horizon-ui-view-mode "Horizon"
  "A lesson or a review being worked through.
\\{horizon-session-mode-map}"
  (add-hook 'kill-buffer-hook #'horizon-session--cancel-timer nil t))

(with-eval-after-load 'evil
  (evil-set-initial-state 'horizon-session-mode 'normal)
  (evil-make-overriding-map horizon-session-mode-map 'normal))
(with-eval-after-load 'evil-snipe
  (add-to-list 'evil-snipe-disabled-modes 'horizon-session-mode))

(defconst horizon-session-wishes
  '((easier . "Easier than the version before, which was too hard for this learner: smaller steps, a worked example before each question, simpler numbers and cases, more hints.")
    (harder . "Harder than the version before, which was too easy for this learner: less guidance, fewer hints, questions that need two steps of thought, a transfer to a case not shown before."))
  "Wishes for a lesson composed anew, by name.")

(defun horizon-session-anew (&optional how)
  "Have the lesson composed anew.
HOW is `easier', `harder', or nil to say in words how it should be."
  (interactive
   (list (pcase (completing-read "Compose this lesson anew: " '("easier" "harder" "differently, in my words") nil t)
           ("easier" 'easier) ("harder" 'harder))))
  (let* ((course (horizon-session--get :course)) (lesson (horizon-session--get :lesson))
         (wish (or (cdr (assq how horizon-session-wishes))
                   (horizon-prompt-read "How should this lesson be? "))))
    (unless (and course lesson horizon-anew-function) (user-error "Only a lesson can be composed anew"))
    (when (string-blank-p wish) (user-error "Nothing said"))
    (horizon-session--cancel-timer)
    (funcall horizon-anew-function course lesson
             ;; What it was like goes along, so that \"easier\" has something to be easier than.
             (concat wish (when-let* ((scheme (plist-get lesson :scheme)))
                            (format " The version before went like this: %s" scheme))))))

(defun horizon-session--bar ()
  (append
   (cond ((null (horizon-session--entry)) nil)
         ((horizon-session-step-done-p)
          (list (list "c" "continue" #'horizon-session-continue "go on to the next step")))
         ((horizon-session--open-exercise)
          (append (list (list "c" "check" #'horizon-session-continue "see how the answer did"))
                  (when (horizon-ui-prop (horizon-session--open-exercise) :hints)
                    (list (list "H" "hint" #'horizon-session-hint "show the next hint"))))))
   (when (fboundp 'horizon-ask)
     (list (list "a" "ask" #'horizon-ask "ask about what the keyboard is on, or the step")))
   (list (list "q" "leave" #'horizon-session-leave "leave; the lesson waits where it was left"))))

(defun horizon-session--title ()
  (let ((course (horizon-session--get :course)) (lesson (horizon-session--get :lesson)))
    (if (eq (horizon-session--get :kind) 'review) "Review"
      (format "%s › %s" (plist-get course :title) (plist-get lesson :title)))))

(defun horizon-session--open (kind course lesson entries &optional more)
  "Show a session of KIND over ENTRIES, for LESSON of COURSE."
  (let ((buffer (get-buffer-create "*horizon*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'horizon-session-mode) (horizon-session-mode))
      (setq horizon-session
            (append more
                    (list :kind kind :course course :lesson lesson :queue entries
                          :shown 1 :total (length entries)
                          :firsts (make-hash-table :test #'equal)
                          :started (float-time))))
      (setq horizon-ui-host
            (list :graded #'horizon-session--graded :changed #'horizon-session--changed
                  :emit #'horizon-session--emit :bar #'horizon-session--bar
                  :title #'horizon-session--title
                  :menu (lambda (place) (and (fboundp 'horizon-ask-menu) (horizon-ask-menu place)))
                  :default (lambda () #'horizon-session-continue)))
      (pop-to-buffer-same-window buffer)
      (horizon-session--show))
    buffer))

(defun horizon-session--entries (course lesson)
  "The steps of LESSON of COURSE as entries, each with its tree checked."
  (cl-loop for step in (plist-get lesson :steps) for n from 1
           for tree = (car (horizon-ui-check (copy-tree step)))
           when tree
           collect (list :tree tree :index n
                         :course (plist-get course :id) :lesson (plist-get lesson :id)
                         :key (format "%s/%d" (horizon-lesson-key course lesson) n))))

(defun horizon-session-start (course lesson)
  "Work through LESSON of COURSE, from where it was left if it was."
  (let* ((entries (horizon-session--entries course lesson))
         (resume (horizon-pref :resume))
         (from (and (equal (car resume) (horizon-lesson-key course lesson)) (cadr resume)))
         (rest (if from (or (cl-member from entries :key (lambda (e) (plist-get e :index))) entries)
                 entries)))
    (unless entries (user-error "This lesson has no steps yet"))
    (horizon-session--open 'lesson course lesson rest
                           (list :shown (1+ (- (length entries) (length rest)))
                                 :total (length entries)))))

(defun horizon-session--alone (step exercise)
  "STEP with no exercise but EXERCISE.
What the exercise refers to (\"the code above\", \"this plot\") stays on
screen in a review; the other questions of the step do not."
  (cl-labels ((strip (node)
                (cond ((eq node exercise) node)
                      ((horizon-ui-exercise-p node) nil)
                      ((plist-get node :children)
                       (plist-put (copy-sequence node) :children
                                  (delq nil (mapcar #'strip (plist-get node :children)))))
                      (t node))))
    (strip step)))

(defun horizon-session-review-entries (&optional limit)
  "The exercises due for review as entries, at most LIMIT."
  (let (entries)
    (dolist (id (horizon-memories-due))
      (when (or (null limit) (< (length entries) limit))
        (when-let* ((memory (horizon-memory id))
                    (course (horizon-course (plist-get memory :course)))
                    (lesson (horizon-course-lesson course (plist-get memory :lesson)))
                    (step (nth (1- (or (plist-get memory :step) 1)) (plist-get lesson :steps)))
                    ;; The lesson may bring parts of its own.
                    (tree (progn (horizon-lesson-prepare lesson)
                                 (car (horizon-ui-check (copy-tree step)))))
                    (node (horizon-ui-find tree (plist-get memory :exercise))))
          (push (list :tree (horizon-session--alone tree node) :index (plist-get memory :step) :memory id
                      :course (plist-get course :id) :lesson (plist-get lesson :id)
                      :key id)
                entries))))
    (nreverse entries)))

(defun horizon-session-review (&optional limit)
  "Work through what is due for review, at most LIMIT exercises (20)."
  (interactive)
  (let ((entries (horizon-session-review-entries (or limit 20))))
    (if (null entries) (message "Nothing is due for review")
      (horizon-session--open 'review nil nil entries))))

(provide 'horizon-session)
;;; horizon-session.el ends here
