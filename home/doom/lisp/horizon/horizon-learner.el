;;; horizon-learner.el --- What the learner did and knows -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; The learner's side of Horizon, kept apart from the courses: what was
;; answered (a log that only grows, one event a line), what is remembered
;; (a *memory* per exercise, scheduled by `horizon-fsrs'), which lessons
;; are done, what the learner said about themselves, and their settings.
;; All of it lives under `horizon-state-directory', outside any repository.
;;
;; Words: the one who learns is the *learner*.  A *memory* is what the
;; schedule tracks for one exercise; a *concept* is what an exercise tests,
;; and several memories can belong to one concept.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-fsrs)

(defcustom horizon-directory
  (expand-file-name "horizon/courses/" (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "Where the courses are: one Org file each."
  :type 'directory :group 'horizon)

(defcustom horizon-state-directory
  (expand-file-name "horizon/" (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Where the learner's state and log are."
  :type 'directory :group 'horizon)

(defcustom horizon-day-starts 4
  "The hour a day begins: what is done before it counts for the day before."
  :type 'integer :group 'horizon)

;;;; What was learned

(defvar horizon--state nil
  "The state, a plist, once read: :memories (a hash table of a memory's id
to the memory), :lessons (a hash table of a lesson's id to the time it was
finished), :xp, :awards (a hash table of keys points were given for), :prefs
\(a plist), :todo (topics to learn), :repairs (days put back into a streak),
:profile (a hash table of a topic to what the learner said about themselves),
:schemes (a hash table of a lesson's id to how the learner liked its shape).")

(defun horizon--state-file () (expand-file-name "state.eld" horizon-state-directory))
(defun horizon--log-file () (expand-file-name "log.eld" horizon-state-directory))

(defun horizon--fresh-state ()
  (list :memories (make-hash-table :test #'equal) :lessons (make-hash-table :test #'equal)
        :xp 0 :awards (make-hash-table :test #'equal) :prefs nil :todo nil :repairs nil
        :profile (make-hash-table :test #'equal) :schemes (make-hash-table :test #'equal)))

(defun horizon-state ()
  "The state, read from its file the first time."
  (or horizon--state
      (setq horizon--state
            (let ((file (horizon--state-file)) (fresh (horizon--fresh-state)))
              (or (and (file-readable-p file)
                       (condition-case nil
                           (let ((read (with-temp-buffer
                                         (insert-file-contents file)
                                         (read (current-buffer)))))
                             (dolist (key '(:memories :lessons :awards :profile :schemes))
                               (unless (hash-table-p (plist-get read key))
                                 (setq read (plist-put read key (plist-get fresh key)))))
                             read)
                         (error nil)))
                  fresh)))))

(defun horizon-save ()
  "Write the state to its file, whole or not at all."
  (when horizon--state
    (make-directory horizon-state-directory t)
    (let ((file (horizon--state-file))
          (temp (make-temp-file (expand-file-name "state" horizon-state-directory)))
          (print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
      (with-temp-file temp (prin1 horizon--state (current-buffer)) (insert "\n"))
      (rename-file temp file t))))

(defun horizon-pref (key &optional default)
  "The preference KEY, or DEFAULT."
  (let ((prefs (plist-get (horizon-state) :prefs)))
    (if (plist-member prefs key) (plist-get prefs key) default)))

(defun horizon-set-pref (key value)
  "Remember VALUE as the preference KEY."
  (let ((state (horizon-state)))
    (setq horizon--state (plist-put state :prefs (plist-put (plist-get state :prefs) key value)))
    (horizon-save)
    value))

;;;; What the learner says about themselves

(defconst horizon-about-fields
  '((:name "Name" "What you are called")
    (:languages "Languages" "Which you speak; say which one lessons should be in")
    (:profession "What you do" "At school, software developer, nurse, gardener")
    (:interests "Interests" "What you like: examples are taken from there")
    (:knows "What you know" "Schooling, fields you are at home in")
    (:age "Age" "So that examples and tone fit")
    (:location "Where you live" "Units, customs and examples from there")
    (:more "Anything else" "Whatever every lesson should take into account"))
  "What a learner may say about themselves: a key, a label, what it is for.
All of it is optional; nothing is asked twice.")

(defun horizon-about (&optional key)
  "What the learner said about themselves, a plist; with KEY, that one."
  (let ((about (horizon-pref :about)))
    (if key (plist-get about key) about)))

(defun horizon-set-about (key value)
  "Remember VALUE, a string, as what the learner says on KEY; blank forgets it."
  (let* ((value (and (stringp value) (not (string-blank-p value)) (string-trim value)))
         (about (cl-loop for (k v) on (horizon-about) by #'cddr
                         unless (eq k key) append (list k v))))
    (horizon-set-pref :about (if value (append about (list key value)) about))
    value))

(defun horizon-about-text ()
  "What the learner said about themselves, as words for the model; nil without."
  ;; The labels speak to the learner (\"What you do\"); the model gets the keys.
  (when-let* ((lines (cl-loop for (key) in horizon-about-fields
                              for value = (horizon-about key)
                              when value collect (format "- %s: %s" (substring (symbol-name key) 1) value))))
    (concat "Who the learner is, as they say themselves. Let it choose examples, language, tone and what can be taken for granted. Do not recite it, do not flatter, and do not use their name more than a teacher who knows them would.\n"
            (string-join lines "\n"))))

(defun horizon-log (&rest event)
  "Add EVENT, a plist, to the log, with the time unless it has one."
  (let ((event (if (plist-member event :time) event
                 (append (list :time (float-time)) event)))
        (print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
    (make-directory horizon-state-directory t)
    (write-region (concat (prin1-to-string event) "\n") nil (horizon--log-file) t 'silent)
    event))

(defun horizon-log-events ()
  "Every event of the log, oldest first.  A line that cannot be read is left out."
  (let ((file (horizon--log-file)) events)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        ;; One event a line, so a line cut short costs only itself.
        (while (not (eobp))
          (let ((event (ignore-errors
                         (car (read-from-string
                               (buffer-substring (point) (line-end-position)))))))
            (when (and (consp event) (keywordp (car event))) (push event events)))
          (forward-line 1))))
    (nreverse events)))

(defun horizon-day (&optional time)
  "The day of TIME (now) as \"2026-01-31\"; it begins at `horizon-day-starts'."
  (format-time-string "%F" (time-subtract (or time (current-time))
                                          (* 3600 horizon-day-starts))))

(defun horizon--day-before (day)
  (pcase-let ((`(,y ,m ,d) (mapcar #'string-to-number (split-string day "-"))))
    (format-time-string "%F" (encode-time 0 0 12 (1- d) m y))))

(defvar horizon-gamification)

(defun horizon-streaks-p ()
  "Non-nil when the days in a row are shown and spoken of.
The learner says so in the settings (the preference :streaks, `on' or
`off'); where they said nothing, the days in a row belong to the full game."
  (pcase (horizon-pref :streaks)
    ('on t)
    ('off nil)
    (_ (eq (bound-and-true-p horizon-gamification) 'full))))

(defun horizon-streak (days &optional today)
  "The days in a row up to TODAY among DAYS, a list of day strings.
A streak holds while today is still open: yesterday counts as its end."
  (let* ((today (or today (horizon-day)))
         (day (if (member today days) today (horizon--day-before today)))
         (n 0))
    (while (member day days)
      (setq n (1+ n) day (horizon--day-before day)))
    n))

(defun horizon-active-days ()
  "The days something was answered or read, from the log, with days repaired."
  (delete-dups
   (append (mapcar (lambda (event) (horizon-day (plist-get event :time)))
                   (cl-remove-if-not (lambda (e) (memq (plist-get e :what) '(answer lesson review)))
                                     (horizon-log-events)))
           (copy-sequence (plist-get (horizon-state) :repairs)))))

(defun horizon-award (key points)
  "Give POINTS for KEY, once: the same KEY never counts twice.  The points given."
  (let* ((state (horizon-state)) (awards (plist-get state :awards)))
    (if (gethash key awards) 0
      (puthash key points awards)
      (setq horizon--state (plist-put state :xp (+ points (or (plist-get state :xp) 0))))
      points)))

(defun horizon-level (xp)
  "The level XP points make, and the points into it and the points it takes:
\(LEVEL INTO NEEDED).  Level 1 takes 100 points, each further one 50 more."
  (let ((level 1) (need 100) (left (max 0 xp)))
    (while (>= left need)
      (setq left (- left need) level (1+ level) need (+ 100 (* 50 (1- level)))))
    (list level left need)))

;;;; Energy: optional, and off unless the learner wants it

(defcustom horizon-energy-size '(5 . 30)
  "How much energy there is, and how many minutes bring one back.
Energy counts only when the learner switched it on in the settings."
  :type '(cons integer integer) :group 'horizon)

(defun horizon-energy-on-p () "Non-nil when the learner wants energy counted." (horizon-pref :energy))

(defun horizon-energy (&optional now)
  "How much energy is left at NOW (now), with what came back by itself."
  (pcase-let* ((`(,full . ,minutes) horizon-energy-size)
               (`(,left . ,since) (or (plist-get (horizon-state) :energy) (cons full (float-time))))
               (back (floor (/ (- (or now (float-time)) since) (* 60.0 minutes)))))
    (min full (+ left (max 0 back)))))

(defun horizon-energy-wait (&optional now)
  "Minutes until one more energy comes back, seen at NOW (now).
Nil when it is full."
  (pcase-let* ((`(,full . ,minutes) horizon-energy-size)
               (`(,_left . ,since) (or (plist-get (horizon-state) :energy) (cons full (float-time)))))
    (when (< (horizon-energy now) full)
      (let ((gone (/ (- (or now (float-time)) since) 60.0)))
        (max 1 (ceiling (- minutes (mod gone minutes))))))))

(defun horizon-energy-add (amount &optional now)
  "Change the energy by AMOUNT at NOW (now), within what there can be.
What is left."
  (let* ((now (or now (float-time)))
         (full (car horizon-energy-size))
         (before (horizon-energy now))
         (left (max 0 (min full (+ before amount))))
         ;; The clock of what comes back starts when it stops being full.
         (since (if (or (>= before full) (>= left full)) now
                  (or (cdr (plist-get (horizon-state) :energy)) now))))
    (setq horizon--state (plist-put (horizon-state) :energy (cons left since)))
    left))

;;;; Memories: what comes back

(defun horizon-memory (id) "The memory ID, or nil." (gethash id (plist-get (horizon-state) :memories)))

(defun horizon-memory-add (id &rest properties)
  "Make the memory ID, due now, unless there is one.  PROPERTIES go into it:
:concept, :course, :lesson, :step, :exercise."
  (let ((memories (plist-get (horizon-state) :memories)))
    (or (gethash id memories)
        (puthash id (append (list :due 0 :reps 0) properties) memories))))

(defun horizon-memory-review (id grade &optional now)
  "Grade the memory ID with GRADE (1 to 4) at NOW; the memory after it."
  (let* ((memories (plist-get (horizon-state) :memories))
         (memory (gethash id memories))
         (now (or now (float-time)))
         (next (horizon-fsrs-review memory grade now)))
    ;; What says where the memory belongs stays.
    (cl-loop for (key value) on memory by #'cddr
             unless (plist-member next key) do (setq next (append next (list key value))))
    (puthash id next memories)))

(defun horizon-memories-due (&optional now)
  "The ids of the memories due at NOW, the one longest due first, and never
the same concept twice in a row where another can come between."
  (let* ((now (or now (float-time))) due)
    (maphash (lambda (id memory) (when (horizon-fsrs-due-p memory now) (push (cons id memory) due)))
             (plist-get (horizon-state) :memories))
    (setq due (sort due (lambda (a b) (< (or (plist-get (cdr a) :due) 0)
                                         (or (plist-get (cdr b) :due) 0)))))
    (let (out last)
      (while due
        (let ((next (or (cl-find-if-not (lambda (c) (equal (plist-get (cdr c) :concept) last)) due)
                        (car due))))
          (setq due (delq next due) last (plist-get (cdr next) :concept))
          (push (car next) out)))
      (nreverse out))))

(defun horizon-concepts ()
  "What is known of each concept: an alist of concept to a plist :memories
:due (how many are due) :stability (the least of its memories, in days)
:mastery (0 to 1: the part of its memories that are not due)."
  (let ((now (float-time)) (table (make-hash-table :test #'equal)) out)
    (maphash (lambda (_id memory)
               (when-let* ((concept (plist-get memory :concept)))
                 (push memory (gethash concept table))))
             (plist-get (horizon-state) :memories))
    (maphash (lambda (concept memories)
               (let ((due (cl-count-if (lambda (c) (horizon-fsrs-due-p c now)) memories))
                     (seen (cl-remove-if-not (lambda (c) (plist-get c :s)) memories)))
                 (push (list concept :memories (length memories) :due due
                             :stability (and seen (apply #'min (mapcar (lambda (c) (plist-get c :s)) seen)))
                             :mastery (/ (float (- (length memories) due)) (length memories)))
                       out)))
             table)
    (sort out (lambda (a b) (string< (car a) (car b))))))

(defun horizon-forget-lesson (course-id lesson-id)
  "Drop what is remembered of the exercises of a lesson: it is composed anew.
Returns how many memories went."
  (let ((memories (plist-get (horizon-state) :memories)) gone)
    (maphash (lambda (key memory)
               (when (and (equal (plist-get memory :course) course-id)
                          (equal (plist-get memory :lesson) lesson-id))
                 (push key gone)))
             memories)
    (dolist (key gone) (remhash key memories))
    (when gone (horizon-save))
    (length gone)))

(defun horizon-grade-of-credit (credit)
  "The grade from 1 to 4 the schedule gets for CREDIT, from 0 to 1."
  (cond ((>= credit 1) 3) ((>= credit 0.5) 2) (t 1)))

(provide 'horizon-learner)
;;; horizon-learner.el ends here
