;;; horizon-versions.el --- Customizing a course or a lesson, and what they were before -*- lexical-binding: t; -*-

;;; Commentary:

;; A course is planned once and a lesson composed once, but the learner
;; goes on knowing better what they want.  So both can be customized in
;; the learner's own words: "less theory in the second unit and a unit on
;; testing at the end", "the third step with an example from music".  The
;; model gets what there is and the wish, and changes what the wish asks
;; for.  What is there stays until the changed one has come and holds.
;;
;; Nothing is lost by it.  Before a course file is changed here, and after,
;; strata is given its text where it records (`strata-record-file'): so
;; every state a course was in can be looked at, compared with the one
;; before, and brought back, the whole course or one lesson of it.  The
;; course keeps a short list of what was done to it (:changes), written
;; into its file, so each state says itself what made it.
;;
;;   `horizon-course-customize'   the plan of a course, in your words
;;   `horizon-lesson-customize'   one lesson, in your words
;;   `horizon-course-timeline'    the states of a course, newest first
;;   `horizon-lesson-timeline'    the states of one lesson
;;
;; Where strata does not record, customizing works all the same and the
;; timelines show what there is now and say why there is no more.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-course)
(require 'horizon-learner)
(require 'horizon-author)

(declare-function strata-record-file "strata-record")
(declare-function strata-file-texts "strata-record")
(declare-function strata-file-text "strata-record")
(defvar strata-record-mode)
(defvar horizon-session)
(defvar horizon-views--current)
(declare-function horizon "horizon")
(declare-function horizon-open-lesson "horizon")
(declare-function horizon--refresh-home "horizon")
(declare-function horizon--read-course "horizon")
(declare-function horizon-views--show "horizon-views")
(declare-function horizon-views-refresh "horizon-views")
(declare-function horizon-prompt-read "horizon-prompt")
(declare-function horizon-ui-find "horizon-ui")
(declare-function horizon-ui-exercises "horizon-ui-exercise")

;;;; Keeping a state

(defun horizon-versions-recorded-p ()
  "Non-nil where strata records, so that states of a course are kept."
  (and (fboundp 'strata-record-file) (fboundp 'strata-file-texts)
       (bound-and-true-p strata-record-mode)))

(defun horizon-versions-keep (course)
  "Give strata the file of COURSE as it is now; non-nil if it has it."
  (when (horizon-versions-recorded-p)
    (ignore-errors (strata-record-file (horizon-course-file course) '(:author agent :name "horizon")))))

(defconst horizon-versions-changes 40
  "How many of the things done to a course its file remembers.")

(defun horizon-versions--note (course &rest entry)
  "COURSE with ENTRY, a plist, as the newest of what was done to it.
ENTRY has :what (`course', `lesson', `back', `lesson-back'), and with it
:wish, :lesson (a title), :said, :from (a time); when it was is added."
  (plist-put course :changes
             (seq-take (cons (append (list :time (float-time)) entry) (plist-get course :changes))
                       horizon-versions-changes)))

(defun horizon-versions--write (course &rest entry)
  "Write COURSE with ENTRY noted, its state before and after kept; the course."
  (let ((id (plist-get course :id)))
    (horizon-versions-keep course)
    (horizon-course-write (apply #'horizon-versions--note course entry))
    (let ((now (horizon-course id)))
      (horizon-versions-keep now)
      now)))

(defun horizon-versions--prune-memories (course lesson)
  "Drop what is remembered of exercises LESSON of COURSE no longer has.
An exercise that is still in its step keeps what is known of it.  Returns
how many memories went."
  (let ((memories (plist-get (horizon-state) :memories))
        (steps (plist-get lesson :steps))
        gone)
    (maphash
     (lambda (key memory)
       (when (and (equal (plist-get memory :course) (plist-get course :id))
                  (equal (plist-get memory :lesson) (plist-get lesson :id)))
         (let* ((at (plist-get memory :step))
                (exercise (plist-get memory :exercise))
                ;; Steps are counted from one where a memory is made.
                (step (and (integerp at) (> at 0) (nth (1- at) steps))))
           (unless (and exercise
                        (if (integerp at)
                            (and step (horizon-ui-find step exercise))
                          (cl-some (lambda (one) (horizon-ui-find one exercise)) steps)))
             (push key gone)))))
     memories)
    (dolist (key gone) (remhash key memories))
    (when gone (horizon-save))
    (length gone)))

;;;; Customizing

(defvar horizon-versions--busy nil
  "What is being customized now.
Ids of courses, and of lessons as COURSE/LESSON.")

(defun horizon-versions-busy-p (course &optional lesson)
  "Non-nil while COURSE, or LESSON of it, is being customized."
  (member (if lesson (format "%s/%s" (plist-get course :id) (plist-get lesson :id)) (plist-get course :id))
          horizon-versions--busy))

(defun horizon-versions--here ()
  "The course and the lesson the current buffer shows, as a cons, or nil."
  (when-let* ((session (and (boundp 'horizon-session) horizon-session))
              (course (plist-get session :course))
              (lesson (plist-get session :lesson)))
    (cons course lesson)))

(defun horizon-versions--read-lesson (prompt)
  "Ask with PROMPT for a composed lesson; a cons of its course and itself.
In a lesson it is that one, unasked."
  (or (horizon-versions--here)
      (let* ((course (horizon--read-course (concat prompt "in the course: ")))
             (lessons (cl-remove-if-not #'horizon-lesson-ready-p (horizon-course-lessons course)))
             (titles (mapcar (lambda (lesson) (cons (plist-get lesson :title) lesson)) lessons)))
        (unless titles (user-error "No lesson of \"%s\" is composed yet" (plist-get course :title)))
        (cons course (cdr (assoc (completing-read prompt titles nil t) titles))))))

(defun horizon-versions--arrived ()
  "Draw again what shows courses, after one of them changed."
  (cond ((and (fboundp 'horizon-views-refresh) (bound-and-true-p horizon-views--current)
              (memq horizon-views--current '(horizon-course-timeline horizon-lesson-timeline)))
         (horizon-views-refresh))
        ((fboundp 'horizon--refresh-home) (horizon--refresh-home))))

;;;###autoload
(defun horizon-lesson-customize (course lesson wish)
  "Have LESSON of COURSE changed as WISH says, in your words.
The lesson stays as it is until the changed one has come.  What was
remembered of its exercises stays for those that are still there.  The
state before is kept: `horizon-lesson-timeline' brings it back."
  (interactive
   (pcase-let ((`(,course . ,lesson) (horizon-versions--read-lesson "Customize the lesson: ")))
     (list course lesson
           (horizon-prompt-read (format "Customize \"%s\" (what should be different): "
                                        (plist-get lesson :title))))))
  (let* ((course (horizon-course (plist-get course :id)))
         (lesson (horizon-course-lesson course (plist-get lesson :id)))
         (id (plist-get course :id)) (lesson-id (plist-get lesson :id))
         (key (format "%s/%s" id lesson-id))
         (shown (and (horizon-versions--here) (current-buffer))))
    (when (string-blank-p (or wish "")) (user-error "Nothing said"))
    (unless (horizon-lesson-ready-p lesson)
      (user-error "\"%s\" is not composed yet: there is nothing to customize" (plist-get lesson :title)))
    (when (member key horizon-versions--busy)
      (user-error "\"%s\" is being customized already" (plist-get lesson :title)))
    (horizon-versions-keep course)
    (push key horizon-versions--busy)
    (message "Horizon: \"%s\" is being customized; it stays as it is until that has come" (plist-get lesson :title))
    (horizon-versions--arrived)
    (horizon-author-lesson
     course lesson
     (lambda (now why)
       (setq horizon-versions--busy (delete key horizon-versions--busy))
       (if (null now)
           (progn (horizon-versions--arrived)
                  (message "Horizon: \"%s\" could not be customized and is as it was: %s"
                           (plist-get lesson :title) why))
         (let* ((now (horizon-versions--write (horizon-course id) :what 'lesson
                                              :lesson (plist-get lesson :title) :wish wish))
                (made (horizon-course-lesson now lesson-id)))
           (horizon-versions--prune-memories now made)
           (horizon-log :what 'customized :kind 'lesson :course id :lesson lesson-id)
           ;; Where the lesson is on screen and still selected it begins
           ;; again as it is now; elsewhere a word says that it is ready.
           (if (and shown (buffer-live-p shown) (eq (window-buffer) shown)
                    (equal lesson-id (plist-get (plist-get (buffer-local-value 'horizon-session shown) :lesson)
                                                :id)))
               (horizon-open-lesson now lesson-id)
             (horizon-versions--arrived))
           (message "Horizon: \"%s\" is customized%s" (plist-get lesson :title)
                    (if (horizon-versions-recorded-p) "; the one before is in its timeline" "")))))
     wish)))

(defun horizon-versions--capital (text)
  "TEXT with its first letter large."
  (if (string-empty-p text) text (concat (upcase (substring text 0 1)) (substring text 1))))

(defun horizon-versions--became (what)
  "WHAT became of the lessons of a course, a plist, as one sentence."
  (let ((parts (delq nil
                     (list (when-let* ((added (plist-get what :added)))
                             (format "new: %s" (string-join added ", ")))
                           (when-let* ((anew (plist-get what :anew)))
                             (format "to be composed anew: %s" (string-join anew ", ")))
                           (when-let* ((removed (plist-get what :removed)))
                             (format "left out: %s" (string-join removed ", ")))))))
    (if parts (string-join parts "; ") "no lesson was added, left out or planned anew")))

;;;###autoload
(defun horizon-course-customize (course wish)
  "Have the plan of COURSE changed as WISH says, in your words.
Units and lessons can be added, left out, reordered and planned anew.  A
lesson that stays as it was planned keeps what was composed for it and
what you did in it.  Before lessons are left out or composed anew you are
asked.  The state before is kept: `horizon-course-timeline' brings it
back."
  (interactive
   (let ((course (or (car (horizon-versions--here)) (horizon--read-course "Customize the course: "))))
     (list course (horizon-prompt-read (format "Customize \"%s\" (what should be different): "
                                               (plist-get course :title))))))
  (let* ((course (horizon-course (plist-get course :id)))
         (id (plist-get course :id)))
    (when (string-blank-p (or wish "")) (user-error "Nothing said"))
    (when (member id horizon-versions--busy)
      (user-error "\"%s\" is being customized already" (plist-get course :title)))
    (push id horizon-versions--busy)
    (message "Horizon: the plan of \"%s\" is being customized …" (plist-get course :title))
    (horizon-versions--arrived)
    (horizon-author-course-change
     course wish
     (lambda (made why)
       (setq horizon-versions--busy (delete id horizon-versions--busy))
       (pcase-let ((`(,changed . ,what) made))
         (cond
          ((null made)
           (horizon-versions--arrived)
           (message "Horizon: \"%s\" could not be customized and is as it was: %s" (plist-get course :title) why))
          ;; What takes something away is asked first; in a batch Emacs and
          ;; in tests nobody is there to ask.
          ((and (or (plist-get what :removed) (plist-get what :anew))
                (not noninteractive)
                (not (yes-or-no-p
                      (format "%s%s.  Take the plan like this? "
                              (if-let* ((said (plist-get what :said))) (concat said "  ") "")
                              (horizon-versions--capital (horizon-versions--became what))))))
           (horizon-versions--arrived)
           (message "Horizon: \"%s\" is as it was" (plist-get course :title)))
          (t
           ;; The file as it is now: a lesson may have been composed meanwhile.
           (let* ((fresh (horizon-course id))
                  (changed (if (equal (horizon-course-lessons fresh) (horizon-course-lessons course))
                               changed
                             (horizon-versions--merge-composed changed fresh)))
                  (now (horizon-versions--write changed :what 'course :wish wish
                                                :said (plist-get what :said)
                                                :became (horizon-versions--became what))))
             (horizon-log :what 'customized :kind 'course :course id
                          :added (length (plist-get what :added)) :removed (length (plist-get what :removed))
                          :anew (length (plist-get what :anew)))
             (horizon-versions--arrived)
             (message "Horizon: \"%s\" is customized: %s%s" (plist-get now :title)
                      (horizon-versions--became what)
                      (if-let* ((said (plist-get what :said))) (concat ".  " said) ""))))))))))

(defun horizon-versions--merge-composed (changed fresh)
  "CHANGED, a course, with what FRESH has composed for lessons CHANGED lacks.
While a plan is changed a lesson may be composed: it is not thrown away
when the changed plan keeps that lesson as it was planned."
  (dolist (lesson (horizon-course-lessons changed))
    (when-let* (((not (horizon-lesson-ready-p lesson)))
                (there (horizon-course-lesson fresh (plist-get lesson :id)))
                ((horizon-lesson-ready-p there))
                ((equal (plist-get there :objective) (plist-get lesson :objective))))
      (dolist (key '(:steps :scheme :lisp))
        (plist-put lesson key (plist-get there key)))
      (unless (plist-member lesson :steps) (nconc lesson (list :steps (plist-get there :steps))))))
  changed)

;;;; The states there were

(defconst horizon-versions-most 40
  "How many states of a course a timeline reads at most, the newest ones.")

(defun horizon-versions--file-text (file)
  (when (file-readable-p file)
    (with-temp-buffer (insert-file-contents file) (buffer-string))))

(defun horizon-course-versions (course)
  "The states of COURSE there are, newest first.
Each a plist: :time in seconds, :course as it was, :text of its file,
:hash by which strata knows it (not for one only the file has), and :now
for the one the file holds."
  (let* ((file (horizon-course-file course))
         (text (horizon-versions--file-text file))
         (recorded (and (horizon-versions-recorded-p)
                        (seq-take (ignore-errors (strata-file-texts (file-truename file)))
                                  horizon-versions-most)))
         (versions (delq nil
                         (mapcar (lambda (entry)
                                   (when-let* ((was (ignore-errors (strata-file-text (cdr entry))))
                                               (parsed (ignore-errors (horizon-course-parse was))))
                                     (list :time (car entry) :hash (cdr entry) :course parsed :text was)))
                                 recorded))))
    (cond ((null text) versions)
          ((and versions (equal text (plist-get (car versions) :text)))
           (cons (append (car versions) '(:now t)) (cdr versions)))
          (t (cons (list :time (float-time (file-attribute-modification-time (file-attributes file)))
                         :course (horizon-course-parse text) :text text :now t)
                   versions)))))

(defun horizon-versions--lesson-same-p (a b)
  "Non-nil if the lessons A and B are the same to the learner."
  (cl-every (lambda (key) (equal (plist-get a key) (plist-get b key)))
            '(:title :objective :concepts :scheme :lisp :steps)))

(defun horizon-versions-differences (old new)
  "What is different in the course NEW from the course OLD, as sentences.
Nil when a learner would see no difference."
  (let* ((before (horizon-course-lessons old)) (after (horizon-course-lessons new))
         (id (lambda (lesson) (plist-get lesson :id)))
         (ids-before (mapcar id before)) (ids-after (mapcar id after))
         out)
    (cl-flet ((say (format-string &rest arguments) (push (apply #'format format-string arguments) out)))
      (unless (equal (plist-get old :title) (plist-get new :title))
        (say "Called \"%s\"; before, \"%s\"" (plist-get new :title) (plist-get old :title)))
      (unless (equal (plist-get old :summary) (plist-get new :summary)) (say "Summed up in other words"))
      (dolist (lesson after)
        (let ((was (cl-find (funcall id lesson) before :key id :test #'equal)))
          (cond ((null was) (say "New lesson: %s" (plist-get lesson :title)))
                ((horizon-versions--lesson-same-p was lesson))
                ((and (not (horizon-lesson-ready-p was)) (horizon-lesson-ready-p lesson))
                 (say "Composed: %s" (plist-get lesson :title)))
                ((and (horizon-lesson-ready-p was) (not (horizon-lesson-ready-p lesson)))
                 (say "To be composed anew: %s" (plist-get lesson :title)))
                ((not (equal (plist-get was :steps) (plist-get lesson :steps)))
                 (let ((a (length (plist-get was :steps))) (b (length (plist-get lesson :steps))))
                   (say "Other steps in: %s%s" (plist-get lesson :title)
                        (if (= a b) "" (format " (%d; before, %d)" b a)))))
                (t (say "Planned in other words: %s" (plist-get lesson :title))))))
      (dolist (lesson before)
        (unless (member (funcall id lesson) ids-after) (say "Left out: %s" (plist-get lesson :title))))
      (when (and (equal (sort (copy-sequence ids-before) #'string<) (sort (copy-sequence ids-after) #'string<))
                 (not (equal ids-before ids-after)))
        (say "The lessons in another order"))
      (unless (equal (mapcar (lambda (unit) (plist-get unit :title)) (plist-get old :units))
                     (mapcar (lambda (unit) (plist-get unit :title)) (plist-get new :units)))
        (say "The units: %s" (mapconcat (lambda (unit) (plist-get unit :title)) (plist-get new :units) ", ")))
      (unless (equal (plist-get old :introduction) (plist-get new :introduction)) (say "Another introduction"))
      (unless (equal (plist-get old :icon) (plist-get new :icon)) (say "Another icon")))
    (nreverse out)))

(defun horizon-versions--made-by (old new)
  "What made the course NEW out of OLD, as words, or nil if it does not say.
It is the newest thing done to NEW that OLD does not know of."
  (when-let* ((entry (car (plist-get new :changes)))
              ((not (cl-find (plist-get entry :time) (plist-get old :changes)
                             :key (lambda (one) (plist-get one :time)) :test #'equal))))
    (pcase (plist-get entry :what)
      ('course (format "The plan customized: \"%s\"" (plist-get entry :wish)))
      ('lesson (format "\"%s\" customized: \"%s\"" (plist-get entry :lesson) (plist-get entry :wish)))
      ('back (format "Brought back as it was %s" (horizon-versions--when (plist-get entry :from))))
      ('lesson-back (format "\"%s\" brought back as it was %s" (plist-get entry :lesson)
                            (horizon-versions--when (plist-get entry :from)))))))

(defun horizon-versions--when (time)
  "TIME as a day and an hour, the day left out for today."
  (if (not (numberp time)) "before"
    (format-time-string (if (equal (format-time-string "%F" time) (format-time-string "%F")) "today %R" "%F %R")
                        time)))

(defun horizon-lesson-versions (course lesson)
  "The states of LESSON of COURSE there are, newest first.
Each a plist: :time since when at the latest it was so, :lesson as it
was, :hash of the newest state of the course that holds it, :now for the
one in the file, and :made, what made it if the course says.  States of
the course between which the lesson did not change are one state."
  (let* ((id (plist-get lesson :id))
         (versions (horizon-course-versions course))
         out)
    (cl-loop for (version older) on versions
             for here = (horizon-course-lesson (plist-get version :course) id)
             do (when here
                  (let ((made (and older
                                   (when-let* ((entry (car (plist-get (plist-get version :course) :changes)))
                                               ((equal (plist-get entry :lesson) (plist-get here :title))))
                                     (horizon-versions--made-by (plist-get older :course)
                                                                (plist-get version :course))))))
                    (if (and out (horizon-versions--lesson-same-p here (plist-get (car out) :lesson)))
                        ;; The same lesson in an older state of the course:
                        ;; it was so since then.
                        (setcar out (plist-put (plist-put (car out) :time (plist-get version :time))
                                               :made (or made (plist-get (car out) :made))))
                      (push (list :time (plist-get version :time) :lesson here :hash (plist-get version :hash)
                                  :now (plist-get version :now) :made made)
                            out)))))
    (nreverse out)))

;;;; Bringing one back

(defun horizon-versions--find (course hash)
  "The state of COURSE strata knows by HASH, or an error."
  (or (cl-find hash (horizon-course-versions course)
               :key (lambda (version) (plist-get version :hash)) :test #'equal)
      (user-error "That state is no longer in the record")))

(defun horizon-course-bring-back (course hash)
  "Make COURSE what it was in the state strata knows by HASH; the course.
The state it is in now is kept first, so this can be taken back the same
way.  What you did in its lessons is not touched."
  (let* ((version (horizon-versions--find course hash))
         (was (copy-tree (plist-get version :course)))
         (id (plist-get course :id)))
    (setq was (plist-put was :id id))
    (setq was (plist-put was :file (horizon-course-file course)))
    ;; What was done to it since is part of its story.
    (setq was (plist-put was :changes (plist-get (horizon-course id) :changes)))
    (prog1 (horizon-versions--write was :what 'back :from (plist-get version :time))
      (horizon-log :what 'brought-back :kind 'course :course id))))

(defun horizon-lesson-bring-back (course lesson-id hash)
  "Make the lesson LESSON-ID of COURSE what it was in the state HASH; the course.
Only that lesson changes.  The state now is kept first."
  (let* ((version (horizon-versions--find course hash))
         (was (or (horizon-course-lesson (plist-get version :course) lesson-id)
                  (user-error "That state of the course has no such lesson")))
         (now (horizon-course (plist-get course :id)))
         (lesson (or (horizon-course-lesson now lesson-id)
                     (user-error "The course has no such lesson now; bring the course back instead"))))
    (dolist (key '(:title :objective :concepts :idea :scheme :lisp :wishes :steps))
      (if (plist-member lesson key) (plist-put lesson key (plist-get was key))
        (nconc lesson (list key (plist-get was key)))))
    (let* ((written (horizon-versions--write now :what 'lesson-back :lesson (plist-get was :title)
                                             :from (plist-get version :time))))
      (horizon-versions--prune-memories written (horizon-course-lesson written lesson-id))
      (horizon-log :what 'brought-back :kind 'lesson :course (plist-get course :id) :lesson lesson-id)
      written)))

(defun horizon-versions-look (course hash)
  "Show the file of COURSE as it was in the state HASH, to read."
  (let* ((version (horizon-versions--find course hash))
         (buffer (get-buffer-create (format "*horizon: %s, %s*" (plist-get course :title)
                                            (format-time-string "%F %R" (plist-get version :time))))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (plist-get version :text))
        (goto-char (point-min)))
      (when (fboundp 'org-mode) (delay-mode-hooks (org-mode)))
      (setq buffer-read-only t)
      (set-buffer-modified-p nil))
    (pop-to-buffer buffer)))

;;;; The timelines

(defvar horizon-versions--shown nil
  "What the timeline showed last.
The id of a course, or a cons of it and the id of a lesson.")

(defun horizon-versions--exercises (lesson)
  "How many exercises LESSON has."
  (apply #'+ (mapcar (lambda (step) (length (horizon-ui-exercises step))) (plist-get lesson :steps))))

(defun horizon-versions--no-record ()
  "Nodes that say why there are no earlier states, where there are none."
  (unless (horizon-versions-recorded-p)
    '((:type callout
       :props (:tone note :title "Only what there is now"
               :text "strata does not record here, so no earlier state is kept and nothing can be brought back. Customizing works all the same. With strata-record-mode on, every state before and after a change is kept from then on.")))))

;;;###autoload
(defun horizon-course-timeline (&optional course)
  "Show the states COURSE was in, newest first, each with what made it.
A state is kept before and after everything that customizes the course
or a lesson of it, and before one is brought back.  Each can be read,
and brought back.  Asked for by its key, the course is chosen; drawn
again, it is the one shown last."
  (interactive (list (or (car (horizon-versions--here)) (horizon--read-course "Timeline of the course: "))))
  (require 'horizon-views)
  (let* ((course (or (and course (horizon-course (plist-get course :id)))
                     (and (stringp horizon-versions--shown) (horizon-course horizon-versions--shown))
                     (and (consp horizon-versions--shown) (horizon-course (car horizon-versions--shown)))
                     (car (horizon-courses))
                     (user-error "There is no course yet")))
         (id (plist-get course :id))
         (versions (horizon-course-versions course))
         (busy (horizon-versions-busy-p course)))
    (setq horizon-versions--shown id)
    (horizon-views--show
     (format "Timeline of \"%s\"" (plist-get course :title)) #'horizon-course-timeline
     `((:type text
        :props (:tone dim
                :text "The states this course was in, the newest first. One is kept before and after each time the course or a lesson of it is customized, and before one is brought back; strata keeps them. Bringing one back changes the plan and the lessons, never what you did in them."))
       ,@(horizon-versions--no-record)
       ,@(when busy '((:type text :props (:tone accent :text "The plan is being customized …"))))
       (:type row :children
        ((:type button :props (:label "Customize the course…" :tone good :action (emit versions course-customize ,id)
                               :info "Say in your words what should be different about its plan: more, less, another order, another weight"))
         (:type button :props (:label "Another course…" :action (emit versions course-timeline)
                               :info "The timeline of another of your courses"))))
       ,@(when (cdr versions)
           `((:type timeline
              :props (:events
                      ,(cl-loop for (version older) on versions
                                collect (list :when (horizon-versions--when (plist-get version :time))
                                              :label (or (and older
                                                              (horizon-versions--made-by (plist-get older :course)
                                                                                         (plist-get version :course)))
                                                         (if (plist-get version :now) "As it is now"
                                                           "Kept as it was then"))
                                              :info (format "%d lessons, %d composed"
                                                            (length (horizon-course-lessons (plist-get version :course)))
                                                            (cl-count-if #'horizon-lesson-ready-p
                                                                         (horizon-course-lessons
                                                                          (plist-get version :course))))))))))
       ,@(cl-loop
          for (version older) on versions for n from 0
          collect
          (let* ((was (plist-get version :course))
                 (lessons (horizon-course-lessons was))
                 (made (and older (horizon-versions--made-by (plist-get older :course) was)))
                 (differences (and older (horizon-versions-differences (plist-get older :course) was)))
                 (entry (and made (car (plist-get was :changes)))))
            `(:type card :id ,(format "state-%d" n)
              :props (:title ,(concat (horizon-versions--when (plist-get version :time))
                                      (if (plist-get version :now) "  ·  as it is now" ""))
                      :tone ,(if (plist-get version :now) 'good 'plain))
              :children
              ((:type text
                :props (:text ,(format "%d lessons in %d units, %d of them composed."
                                       (length lessons) (length (plist-get was :units))
                                       (cl-count-if #'horizon-lesson-ready-p lessons))))
               ,@(when made `((:type text :props (:tone accent :text ,made))))
               ,@(when-let* ((said (plist-get entry :said)))
                   `((:type text :props (:tone dim :text ,said))))
               ,@(cond (differences
                        `((:type text
                           :props (:tone dim
                                   :text ,(concat "Different from the state before:\n- "
                                                  (string-join differences "\n- "))))))
                       (older '((:type text :props (:tone dim :text "Nothing a learner would see is different from the state before."))))
                       (t '((:type text :props (:tone dim :text "The oldest state that was kept.")))))
               ,@(when (plist-get version :hash)
                   `((:type row :children
                      (,@(unless (plist-get version :now)
                           `((:type button
                              :props (:label "Bring this one back" :action (emit versions course-back ,id ,(plist-get version :hash))
                                      :info "The course becomes what it was then. The state now is kept first, so it can be taken back"))))
                       (:type button
                        :props (:label "Read its file" :tone plain :action (emit versions look ,id ,(plist-get version :hash))
                                :info "The course file as it was then, beside this view"))))))))))))))

;;;###autoload
(defun horizon-lesson-timeline (&optional course lesson)
  "Show the states LESSON of COURSE was in, newest first.
Each says how it went, how many steps and exercises it had and what made
it, and can be brought back; only that lesson changes then.  Asked for by
its key, the lesson is the one on screen or is chosen."
  (interactive (pcase-let ((`(,course . ,lesson) (horizon-versions--read-lesson "Timeline of the lesson: ")))
                 (list course lesson)))
  (require 'horizon-views)
  (let* ((shown (and (consp horizon-versions--shown) horizon-versions--shown))
         (course (or (and course (horizon-course (plist-get course :id)))
                     (and shown (horizon-course (car shown)))
                     (user-error "No lesson was chosen")))
         (lesson (or (horizon-course-lesson course (or (plist-get lesson :id) (cdr shown)))
                     (user-error "The course has no such lesson")))
         (id (plist-get course :id)) (lesson-id (plist-get lesson :id))
         (versions (horizon-lesson-versions course lesson))
         (busy (horizon-versions-busy-p course lesson)))
    (setq horizon-versions--shown (cons id lesson-id))
    (horizon-views--show
     (format "Timeline of the lesson \"%s\"" (plist-get lesson :title)) #'horizon-lesson-timeline
     `((:type text
        :props (:tone dim
                :text ,(format "The states this lesson of \"%s\" was in, the newest first. Bringing one back changes this lesson only; what is remembered of its exercises stays for those the lesson then has."
                               (plist-get course :title))))
       ,@(horizon-versions--no-record)
       ,@(when busy '((:type text :props (:tone accent :text "The lesson is being customized; it stays as it is until that has come …"))))
       (:type row :children
        (,@(when (horizon-lesson-ready-p lesson)
             `((:type button :props (:label "Customize this lesson…" :tone good
                                     :action (emit versions lesson-customize ,id ,lesson-id)
                                     :info "Say in your words what should be different; the rest stays as it is"))
               (:type button :props (:label "Open the lesson" :action (emit versions lesson-open ,id ,lesson-id)
                                     :info "Work through it as it is now"))))
         (:type button :props (:label "The course's timeline" :action (emit versions course-timeline ,id)
                               :info "The states of the whole course"))))
       ,@(cl-loop
          for version in versions for n from 0
          collect
          (let* ((was (plist-get version :lesson))
                 (ready (horizon-lesson-ready-p was)))
            `(:type card :id ,(format "state-%d" n)
              :props (:title ,(concat (horizon-versions--when (plist-get version :time))
                                      (if (plist-get version :now) "  ·  as it is now" ""))
                      :tone ,(if (plist-get version :now) 'good 'plain))
              :children
              ((:type text
                :props (:text ,(if ready
                                   (format "%d steps, %d exercises.%s" (length (plist-get was :steps))
                                           (horizon-versions--exercises was)
                                           (if-let* ((scheme (plist-get was :scheme))) (concat "  " scheme) ""))
                                 "Planned, not composed.")))
               ,@(unless (equal (plist-get was :objective) (plist-get lesson :objective))
                   `((:type text :props (:tone dim :text ,(format "Its objective then: %s"
                                                                  (or (plist-get was :objective) "none"))))))
               ,@(when-let* ((made (plist-get version :made)))
                   `((:type text :props (:tone accent :text ,made))))
               ,@(when (and (plist-get version :hash) (not (plist-get version :now)))
                   `((:type row :children
                      ((:type button
                        :props (:label "Bring this one back" :action (emit versions lesson-back ,id ,lesson-id ,(plist-get version :hash))
                                :info "The lesson becomes what it was then. The state now is kept first, so it can be taken back"))))))))))))))

;;;; What the buttons do

(defun horizon-versions-emit (what &rest arguments)
  "Do WHAT a button of a timeline or of a course asks for, with ARGUMENTS."
  (pcase what
    ('course-timeline (if (car arguments) (horizon-course-timeline (horizon-course (car arguments)))
                        (horizon-course-timeline (horizon--read-course "Timeline of the course: "))))
    ('lesson-timeline (let ((course (horizon-course (nth 0 arguments))))
                        (horizon-lesson-timeline course (horizon-course-lesson course (nth 1 arguments)))))
    ('course-customize (let ((course (horizon-course (car arguments))))
                         (horizon-course-customize
                          course (horizon-prompt-read (format "Customize \"%s\" (what should be different): "
                                                              (plist-get course :title))))))
    ('lesson-customize (let* ((course (horizon-course (nth 0 arguments)))
                              (lesson (horizon-course-lesson course (nth 1 arguments))))
                         (horizon-lesson-customize
                          course lesson (horizon-prompt-read (format "Customize \"%s\" (what should be different): "
                                                                     (plist-get lesson :title))))))
    ('lesson-open (horizon-open-lesson (horizon-course (nth 0 arguments)) (nth 1 arguments)))
    ('course-back (let ((course (horizon-course (nth 0 arguments))))
                    (when (or noninteractive
                              (yes-or-no-p (format "Make \"%s\" what it was then?  (The state now is kept.) "
                                                   (plist-get course :title))))
                      (horizon-course-bring-back course (nth 1 arguments))
                      (horizon-course-timeline (horizon-course (nth 0 arguments)))
                      (message "Horizon: the course is as it was then; the state before that is in the timeline"))))
    ('lesson-back (let ((course (horizon-course (nth 0 arguments))))
                    (horizon-lesson-bring-back course (nth 1 arguments) (nth 2 arguments))
                    (let ((now (horizon-course (nth 0 arguments))))
                      (horizon-lesson-timeline now (horizon-course-lesson now (nth 1 arguments))))
                    (message "Horizon: the lesson is as it was then; the state before that is in the timeline")))
    ('look (horizon-versions-look (horizon-course (nth 0 arguments)) (nth 1 arguments)))))

(provide 'horizon-versions)
;;; horizon-versions.el ends here
