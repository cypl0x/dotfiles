;;; horizon-course.el --- Courses as Org files -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A course is about a *topic* and has *units*; a unit has *lessons*; a
;; lesson has *steps*, each one screen: a tree of parts (`horizon-ui').
;;
;; On disk a course is one Org file that reads as what it is and can be
;; changed by hand:
;;
;;   #+title: Sourdough from scratch
;;   #+topic: baking sourdough bread
;;   * Unit: The starter
;;   ** Lesson: What lives in the jar
;;   :PROPERTIES:
;;   :ID: starter-1
;;   :OBJECTIVE: Explain why a starter rises and falls.
;;   :CONCEPTS: wild-yeast feeding-cycle
;;   :END:
;;   *** Step 1
;;   #+begin_src lisp-data
;;   (:type stack :children (...))
;;   #+end_src
;;
;; A step's tree is Lisp data: read, checked against the parts, and drawn.
;; Since it is a file, a course is put under version control, sent to
;; someone, or published like any other file.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)
(require 'horizon-introduction)
(require 'horizon-ui)
(require 'horizon-ui-draw)
(require 'horizon-ui-parts)
(require 'horizon-ui-figure)
(require 'horizon-ui-scene)
(require 'horizon-ui-days)
(require 'horizon-ui-exercise)
(require 'horizon-icon)

(defvar horizon--course-cache (make-hash-table :test #'equal)
  "Courses read: a file to (MODIFIED . COURSE).")

(defun horizon-slug (text)
  "TEXT as a name for files and ids: small letters, digits and dashes."
  (let ((slug (string-trim (replace-regexp-in-string "[^a-z0-9]+" "-" (downcase (or text ""))) "-" "-")))
    (if (string-empty-p slug) "course" (truncate-string-to-width slug 60))))

;;;; Walking a course

(defun horizon-course-lessons (course)
  "Every lesson of COURSE in order."
  (cl-loop for unit in (plist-get course :units) append (plist-get unit :lessons)))

(defun horizon-course-lesson (course id)
  "The lesson ID of COURSE, or nil."
  (cl-find id (horizon-course-lessons course) :key (lambda (lesson) (plist-get lesson :id)) :test #'equal))

(defun horizon-lesson-key (course lesson)
  "The name of LESSON of COURSE in the learner's state."
  (format "%s/%s" (plist-get course :id) (plist-get lesson :id)))

(defun horizon-lesson-done-p (course lesson)
  "Non-nil when the learner finished LESSON of COURSE."
  (gethash (horizon-lesson-key course lesson) (plist-get (horizon-state) :lessons)))

(defun horizon-course-progress (course)
  "How far the learner is in COURSE: (DONE . ALL), counted in lessons."
  (let ((lessons (horizon-course-lessons course)))
    (cons (cl-count-if (lambda (lesson) (horizon-lesson-done-p course lesson)) lessons)
          (length lessons))))

(defun horizon-course-next-lesson (course)
  "The first lesson of COURSE the learner has not finished, or nil."
  (cl-find-if-not (lambda (lesson) (horizon-lesson-done-p course lesson))
                  (horizon-course-lessons course)))

(defun horizon-lesson-ready-p (lesson)
  "Non-nil when LESSON has its steps, so it can be worked through."
  (and (plist-get lesson :steps) t))

;;;; The icon

(defun horizon-course-icon (course)
  "The icon of COURSE, a plist: the one in its file, drawn for it or chosen.
Without one, or with one that cannot be shown: the icon of the library
that suits its title, topic and summary, the same every time."
  (or (horizon-icon-checked (plist-get course :icon))
      (horizon-icon-for (format "%s %s %s" (or (plist-get course :title) "")
                                (or (plist-get course :topic) "") (or (plist-get course :summary) "")))))

;;;; Writing

(defun horizon--print (data)
  "DATA as Lisp text over several lines, readable back."
  (let ((print-length nil) (print-level nil) (print-escape-newlines t))
    (string-trim-right (pp-to-string data))))

(defun horizon--one-line (text)
  (string-trim (replace-regexp-in-string "[ \t\n]+" " " (format "%s" (or text "")))))

(defun horizon-course-text (course)
  "COURSE as the text of its Org file."
  (with-temp-buffer
    (insert (format "#+title: %s\n#+horizon: 1\n#+id: %s\n"
                    (horizon--one-line (plist-get course :title)) (plist-get course :id)))
    (dolist (key '(:topic :summary :created :origin :tutor))
      (when-let* ((value (plist-get course key)))
        (insert (format "#+%s: %s\n" (substring (symbol-name key) 1) (horizon--one-line value)))))
    (let ((more (cl-loop for key in '(:icon :profile :concepts :asked :wishes :material :changes)
                         when (plist-get course key) append (list key (plist-get course key)))))
      (when more
        (insert "\n#+name: about\n#+begin_src lisp-data\n" (horizon--print more) "\n#+end_src\n")))
    ;; What the learner sees first: why, where it is used, what it leads to.
    ;; The one shown, the others that were written (each kind once), and
    ;; what was written to read at length.
    (when-let* ((more (cl-loop for key in '(:introduction :introduction-kind :introductions :reading)
                               when (plist-get course key) append (list key (plist-get course key)))))
      (insert "\n#+name: introduction\n#+begin_src lisp-data\n"
              (horizon--print more) "\n#+end_src\n"))
    (dolist (unit (plist-get course :units))
      (insert (format "\n* %s\n" (horizon--one-line (plist-get unit :title))))
      (when-let* ((summary (plist-get unit :summary))) (insert (horizon--one-line summary) "\n"))
      (dolist (lesson (plist-get unit :lessons))
        (insert (format "\n** %s\n:PROPERTIES:\n:ID: %s\n" (horizon--one-line (plist-get lesson :title))
                        (plist-get lesson :id)))
        (dolist (key '(:objective :idea :scheme :wishes))
          (when-let* ((value (plist-get lesson key)))
            (insert (format ":%s: %s\n" (upcase (substring (symbol-name key) 1)) (horizon--one-line value)))))
        (when-let* ((concepts (plist-get lesson :concepts)))
          (insert (format ":CONCEPTS: %s\n" (string-join concepts " "))))
        (insert ":END:\n")
        (when-let* ((lisp (plist-get lesson :lisp)))
          (insert "\n#+begin_src emacs-lisp\n" (string-trim lisp) "\n#+end_src\n"))
        (cl-loop for step in (plist-get lesson :steps) for n from 1
                 do (insert (format "\n*** Step %d\n#+begin_src lisp-data\n%s\n#+end_src\n"
                                    n (horizon--print step))))
        ;; What the learner asked and wanted to keep: there without a model.
        (dolist (kept (plist-get lesson :kept))
          (insert (format "\n*** Asked: %s\n#+begin_src lisp-data :kept t\n%s\n#+end_src\n"
                          (horizon--one-line (or (plist-get kept :question) ""))
                          (horizon--print kept))))))
    (buffer-string)))

(defun horizon-course-file (course)
  "The file COURSE is kept in."
  (or (plist-get course :file)
      (expand-file-name (concat (plist-get course :id) ".org") horizon-directory)))

(defvar horizon--removed-now nil
  "The names of the courses removed while Emacs runs and not brought back.
A lesson that was under way when its course went does not write it anew.")

(defun horizon-course-write (course)
  "Write COURSE to its file, whole or not at all; the file.
A course that was removed is not written."
  (let* ((file (horizon-course-file course))
         (directory (file-name-directory file))
         (coding-system-for-write 'utf-8-unix))
    (when (member (plist-get course :id) horizon--removed-now)
      (error "The course \"%s\" was removed" (plist-get course :title)))
    (make-directory directory t)
    (let ((temp (make-temp-file (expand-file-name ".course" directory))))
      (with-temp-file temp (insert (horizon-course-text course)))
      (rename-file temp file t))
    (remhash file horizon--course-cache)
    file))

;;;; Reading

(defun horizon--read-data (text)
  "The Lisp data written in TEXT, or nil.  Nothing in it is run."
  (ignore-errors (car (read-from-string text))))

(defun horizon-course-parse (text &optional file)
  "The course written as Org in TEXT; FILE is where it came from."
  (let (course units unit lesson steps kept (case-fold-search t))
    (cl-flet ((close-lesson ()
                (when lesson
                  (setq lesson (plist-put lesson :steps (nreverse steps)) steps nil)
                  (when kept (setq lesson (plist-put lesson :kept (nreverse kept)) kept nil))
                  (setq unit (plist-put unit :lessons (append (plist-get unit :lessons) (list lesson)))
                        lesson nil)))
              (close-unit ()
                (when unit (push unit units) (setq unit nil))))
      (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (while (not (eobp))
          (cond
           ((looking-at "^#\\+\\([a-z]+\\):[ \t]*\\(.*\\)$")
            (let ((key (intern (concat ":" (downcase (match-string 1))))) (value (match-string 2)))
              (when (and (memq key '(:title :id :topic :summary :created :origin :tutor)) (null unit))
                (setq course (plist-put course key value)))))
           ((and lesson (looking-at "^#\\+begin_src lisp-data :kept"))
            (let* ((start (line-beginning-position 2))
                   (end (and (re-search-forward "^#\\+end_src" nil t) (line-beginning-position)))
                   (data (and end (horizon--read-data (buffer-substring start end)))))
              (when data (push data kept))))
           ((looking-at "^#\\+begin_src lisp-data")
            (let* ((start (line-beginning-position 2))
                   (end (and (re-search-forward "^#\\+end_src" nil t) (line-beginning-position)))
                   (data (and end (horizon--read-data (buffer-substring start end)))))
              (cond ((null data))
                    (lesson (push data steps))
                    ((null unit)
                     ;; Only what such a block is for: a file from
                     ;; someone else does not set where the course is kept.
                     (cl-loop for (key value) on data by #'cddr
                              when (memq key '(:icon :profile :concepts :asked :wishes :material :changes :introduction
                                               :introduction-kind :introductions :reading))
                              do (setq course (plist-put course key value)))))))
           ((and lesson (looking-at "^#\\+begin_src emacs-lisp"))
            (let* ((start (line-beginning-position 2))
                   (end (and (re-search-forward "^#\\+end_src" nil t) (line-beginning-position))))
              (when end
                (setq lesson (plist-put lesson :lisp (string-trim (buffer-substring start end)))))))
           ((looking-at "^\\* +\\(.*\\)$")
            (close-lesson) (close-unit)
            (setq unit (list :title (match-string 1))))
           ((looking-at "^\\*\\* +\\(.*\\)$")
            (close-lesson)
            (unless unit (setq unit (list :title "Unit")))
            (setq lesson (list :title (match-string 1))))
           ((and lesson (null steps) (looking-at "^:\\([A-Z]+\\):[ \t]*\\(.*\\)$"))
            (pcase (match-string 1)
              ("ID" (setq lesson (plist-put lesson :id (match-string 2))))
              ("OBJECTIVE" (setq lesson (plist-put lesson :objective (match-string 2))))
              ("IDEA" (setq lesson (plist-put lesson :idea (match-string 2))))
              ("SCHEME" (setq lesson (plist-put lesson :scheme (match-string 2))))
              ("WISHES" (setq lesson (plist-put lesson :wishes (match-string 2))))
              ("CONCEPTS" (setq lesson (plist-put lesson :concepts (split-string (match-string 2) " " t))))))
           ((and unit (null lesson) (not (plist-get unit :lessons))
                 (looking-at "^[^*#:\n].*$"))
            (setq unit (plist-put unit :summary
                                  (string-trim (concat (plist-get unit :summary) " " (match-string 0)))))))
          (forward-line 1)))
      (close-lesson) (close-unit))
    (setq units (nreverse units))
    ;; Every lesson has a name of its own.
    (let ((n 0) seen)
      (dolist (unit units)
        (dolist (lesson (plist-get unit :lessons))
          (cl-incf n)
          (when (or (null (plist-get lesson :id)) (member (plist-get lesson :id) seen))
            (plist-put lesson :id (format "lesson-%d" n)))
          (push (plist-get lesson :id) seen))))
    (setq course (plist-put course :units units))
    (unless (plist-get course :id)
      (setq course (plist-put course :id (horizon-slug (or (and file (file-name-base file))
                                                           (plist-get course :title))))))
    (unless (plist-get course :title) (setq course (plist-put course :title (plist-get course :id))))
    (if file (plist-put course :file file) course)))

(defun horizon-course-read (file)
  "The course in FILE, read again only when the file changed."
  (let* ((file (expand-file-name file))
         (modified (file-attribute-modification-time (file-attributes file)))
         (cached (gethash file horizon--course-cache)))
    (if (and cached (equal (car cached) modified)) (cdr cached)
      (let ((course (with-temp-buffer
                      (insert-file-contents file)
                      (horizon-course-parse (buffer-string) file))))
        (puthash file (cons modified course) horizon--course-cache)
        course))))

(defun horizon-course-files ()
  "The files of the learner's courses, newest first."
  (when (file-directory-p horizon-directory)
    (sort (directory-files horizon-directory t "\\`[^.].*\\.org\\'")
          (lambda (a b) (time-less-p (file-attribute-modification-time (file-attributes b))
                                     (file-attribute-modification-time (file-attributes a)))))))

(defun horizon-courses ()
  "The learner's courses: in the order the learner gave them, else newest first.
A course that has no place in that order yet (a new one) comes first."
  (let ((courses (delq nil (mapcar (lambda (file) (ignore-errors (horizon-course-read file)))
                                   (horizon-course-files))))
        (order (horizon-pref :course-order)))
    (if (null order) courses
      (cl-stable-sort courses #'<
                      :key (lambda (course)
                             (or (cl-position (plist-get course :id) order :test #'equal) -1))))))

(defun horizon-course-move (id where)
  "Give the course ID another place among the learner's courses.
WHERE is `up', `down', `top' or `bottom', or (before . OTHER) or
\(after . OTHER) with the id of another course.  The order is remembered.
Returns non-nil when the course moved."
  (let* ((ids (mapcar (lambda (course) (plist-get course :id)) (horizon-courses)))
         (at (cl-position id ids :test #'equal))
         (others (remove id ids))
         (to (and at
                  (pcase where
                    ('up (max 0 (1- at)))
                    ('down (min (length others) (1+ at)))
                    ('top 0)
                    ('bottom (length others))
                    (`(before . ,other) (cl-position other others :test #'equal))
                    (`(after . ,other) (when-let* ((place (cl-position other others :test #'equal)))
                                         (1+ place)))))))
    (when (and to (/= at to))
      (horizon-set-pref :course-order (append (cl-subseq others 0 to) (list id) (nthcdr to others)))
      t)))

(defun horizon-course-order-forget ()
  "Forget the order the learner gave the courses: the newest comes first again."
  (horizon-set-pref :course-order nil))

(defun horizon-course (id)
  "The course with ID, or nil."
  (cl-find id (horizon-courses) :key (lambda (course) (plist-get course :id)) :test #'equal))

(defun horizon-course-fresh-id (title)
  "A name for a new course titled TITLE that no course has yet."
  (let* ((base (horizon-slug title)) (id base) (n 1))
    (while (file-exists-p (expand-file-name (concat id ".org") horizon-directory))
      (setq id (format "%s-%d" base (cl-incf n))))
    id))

;;;; Removing a course, and having it back

(declare-function strata-record-file "strata-record")
(declare-function strata-file-texts "strata-record")
(declare-function strata-file-text "strata-record")
(declare-function strata-files-under "strata-record")

(defun horizon-removed-directory ()
  "Where the files of removed courses lie."
  (expand-file-name ".removed/" horizon-directory))

(defun horizon-course-remove (course)
  "Take COURSE off the learner's courses; where its file lies from now on.
Nothing is deleted: the file moves to `horizon-removed-directory' under the
time, and strata, where it records, is given the text first.  What the
learner did in the course stays in the state and is there again when the
course comes back."
  (let* ((file (horizon-course-file course))
         (to (expand-file-name (format "%s--%s" (format-time-string "%Y%m%dT%H%M%S")
                                       (file-name-nondirectory file))
                               (horizon-removed-directory))))
    (when (fboundp 'strata-record-file) (ignore-errors (strata-record-file file)))
    (make-directory (file-name-directory to) t)
    (rename-file file to)
    (remhash file horizon--course-cache)
    (cl-pushnew (plist-get course :id) horizon--removed-now :test #'equal)
    to))

(defun horizon--stamp-time (stamp)
  "The time STAMP names, written as 20261225T224800, in seconds."
  (cl-flet ((number (from to) (string-to-number (substring stamp from to))))
    (float-time (encode-time (list (number 13 15) (number 11 13) (number 9 11)
                                   (number 6 8) (number 4 6) (number 0 4) nil -1 nil)))))

(defun horizon--removed-entry (id time text &rest where)
  "What is told of a removed course named ID, removed at TIME, from its TEXT."
  (let ((course (ignore-errors (horizon-course-parse text))))
    (append (list :id id :time time
                  :title (or (plist-get course :title) id)
                  :lessons (length (and course (horizon-course-lessons course))))
            where)))

(defun horizon-removed-courses ()
  "The courses that were removed, newest first.
Each is a plist with :id, :title, :lessons, :time and :file, where it lies;
one that only strata's record still has holds :strata, the name of its text
there, instead of :file."
  (let* ((directory (horizon-removed-directory))
         (kept (when (file-directory-p directory)
                 (delq nil
                       (mapcar
                        (lambda (file)
                          (when (string-match "\\`\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)--\\(.+\\)\\.org\\'"
                                              (file-name-nondirectory file))
                            (let ((id (match-string 2 (file-name-nondirectory file)))
                                  (stamp (match-string 1 (file-name-nondirectory file))))
                              (horizon--removed-entry
                               id (horizon--stamp-time stamp)
                               (with-temp-buffer (insert-file-contents file) (buffer-string))
                               :file file))))
                        (directory-files directory t "\\.org\\'")))))
         (names (mapcar (lambda (entry) (plist-get entry :id)) kept))
         (recorded (when (and (fboundp 'strata-files-under) (bound-and-true-p strata-record-mode))
                     (delq nil
                           (mapcar
                            (lambda (file)
                              (let ((id (file-name-base file)))
                                (unless (or (file-exists-p file) (member id names)
                                            (not (string-suffix-p ".org" file)))
                                  (when-let* ((newest (car (ignore-errors (strata-file-texts file))))
                                              (text (strata-file-text (cdr newest))))
                                    (horizon--removed-entry id (car newest) text :strata (cdr newest))))))
                            (ignore-errors (strata-files-under horizon-directory)))))))
    (sort (append kept recorded)
          (lambda (a b) (> (or (plist-get a :time) 0) (or (plist-get b :time) 0))))))

(defun horizon-course-restore (removed)
  "Bring back REMOVED, one of `horizon-removed-courses'; the course."
  (let* ((id (plist-get removed :id))
         (file (expand-file-name (concat id ".org") horizon-directory)))
    (when (file-exists-p file)
      (user-error "There is a course \"%s\" again; remove or rename that one first" id))
    (make-directory horizon-directory t)
    (cond ((plist-get removed :file) (rename-file (plist-get removed :file) file))
          ((plist-get removed :strata)
           (let ((coding-system-for-write 'utf-8-unix)
                 (text (or (strata-file-text (plist-get removed :strata))
                           (user-error "strata has that text no more"))))
             (with-temp-file file (insert text))))
          (t (user-error "Nothing to bring it back from")))
    (setq horizon--removed-now (delete id horizon--removed-now))
    (remhash file horizon--course-cache)
    (horizon-course-read file)))

(defun horizon-course-forget (removed)
  "Delete the file of REMOVED, a removed course, for good.
What strata recorded of it stays in its record."
  (when-let* ((file (plist-get removed :file)))
    (delete-file file)))

;;;; Badges: what was reached, for those who like to see it

(defconst horizon-badge-list
  '((first-lesson "First lesson" "One lesson worked through" :lessons 1)
    (ten-lessons "Ten lessons" "Ten lessons worked through" :lessons 10)
    (whole-course "A whole course" "Every lesson of a course" :courses 1)
    (week "Seven days" "Seven days in a row" :streak 7)
    (month "Thirty days" "Thirty days in a row" :streak 30)
    (fifty-right "Fifty at once" "Fifty right at the first try" :right 50)
    (reviewer "A hundred reviews" "A hundred answers in reviews" :reviews 100)
    (curious "Ten questions" "Ten questions to the tutor" :asked 10))
  "The badges: a name, what it is called, what for, what is counted, how many.")

(defun horizon--longest-streak (days)
  "The longest run of days in a row among DAYS, a list of day strings."
  (let ((best 0))
    (dolist (day days)
      (unless (member (horizon--day-before day) days)
        ;; A run begins here: count it forward.
        (let ((n 1) (next day))
          (while (progn (setq next (pcase-let ((`(,y ,m ,d) (mapcar #'string-to-number (split-string next "-"))))
                                     (format-time-string "%F" (encode-time 0 0 12 (1+ d) m y))))
                        (member next days))
            (setq n (1+ n)))
          (setq best (max best n)))))
    best))

(defun horizon-badge-counts ()
  "What the badges count, from the state and the log: a plist."
  (let* ((events (horizon-log-events))
         (answers (cl-remove-if-not (lambda (e) (eq (plist-get e :what) 'answer)) events)))
    (list :lessons (hash-table-count (plist-get (horizon-state) :lessons))
          :courses (cl-count-if (lambda (course)
                                  (pcase-let ((`(,done . ,all) (horizon-course-progress course)))
                                    (and (> all 0) (= done all))))
                                (horizon-courses))
          :streak (horizon--longest-streak (horizon-active-days))
          :right (cl-count-if (lambda (e) (and (plist-get e :first) (>= (or (plist-get e :credit) 0) 1))) answers)
          :reviews (cl-count-if (lambda (e) (eq (plist-get e :kind) 'review)) answers)
          :asked (cl-count-if (lambda (e) (eq (plist-get e :what) 'asked)) events))))

(defun horizon-badges ()
  "The badges, each a plist :id :name :words :have :need :earned.
Those for days in a row are left out where the learner wants none shown."
  (let ((counts (horizon-badge-counts)))
    (mapcar (pcase-lambda (`(,id ,name ,words ,what ,need))
              (let ((have (or (plist-get counts what) 0)))
                (list :id id :name name :words words :have (min have need) :need need
                      :earned (>= have need))))
            (if (eq (horizon-pref :streaks) 'off)
                (seq-remove (lambda (badge) (eq (nth 3 badge) :streak)) horizon-badge-list)
              horizon-badge-list))))

;;;; Giving a course away, taking one in

(defun horizon--lisp-in (data)
  "The pieces of Emacs Lisp in DATA, the data of steps, each as text."
  (let (found)
    (cl-labels ((walk (thing)
                  (when (consp thing)
                    (cond ((eq (car thing) :lisp) (push (format "%S" (car-safe (cdr thing))) found))
                          ((and (eq (car thing) 'lisp) (stringp (car-safe (cdr thing))))
                           (push (cadr thing) found)))
                    (while (consp thing)
                      (walk (car thing))
                      (setq thing (cdr thing))))))
      (walk data))
    (nreverse found)))

(defun horizon-course-lisp (course)
  "The Emacs Lisp COURSE brings along: a list of (LESSON-TITLE . TEXTS).
What its introduction brings is under the title \"Introduction\"."
  (append
   (when-let* ((texts (horizon--lisp-in (plist-get course :introduction))))
     (list (cons "Introduction" texts)))
   (cl-loop for lesson in (horizon-course-lessons course)
            for own = (plist-get lesson :lisp)
            for texts = (append (and own (not (string-blank-p own)) (list own))
                                (horizon--lisp-in (plist-get lesson :steps))
                                (horizon--lisp-in (plist-get lesson :kept)))
            when texts collect (cons (plist-get lesson :title) texts))))

(defun horizon-course-export (course file &optional material)
  "Write COURSE to FILE for someone else; FILE.
What is the learner's own stays here: what they said about themselves,
their wishes, what they asked and kept.  The material the course was
built on goes along only when MATERIAL is non-nil."
  (let* ((copy (copy-tree course))
         (coding-system-for-write 'utf-8-unix))
    ;; What was written to read are files on this machine.
    (dolist (key (append '(:profile :asked :wishes :changes :file :reading) (unless material '(:material))))
      (setq copy (plist-put copy key nil)))
    (dolist (lesson (horizon-course-lessons copy))
      (dolist (key '(:kept :wishes))
        (when (plist-member lesson key) (plist-put lesson key nil))))
    (with-temp-file file (insert (horizon-course-text copy)))
    file))

(defun horizon-course-import (file &optional without-lisp)
  "Take the course in FILE in among the learner's own; the course.
It gets a name none of theirs has, and begins without any progress.
With WITHOUT-LISP the lessons that bring Emacs Lisp come empty, to be
composed anew here."
  (let ((course (with-temp-buffer
                  (insert-file-contents file)
                  (horizon-course-parse (buffer-string)))))
    (unless (horizon-course-lessons course) (user-error "There is no course in %s" file))
    (when without-lisp
      (let ((bringing (mapcar #'car (horizon-course-lisp course))))
        (when (horizon--lisp-in (plist-get course :introduction))
          (setq course (plist-put course :introduction nil)))
        (dolist (lesson (horizon-course-lessons course))
          (when (member (plist-get lesson :title) bringing)
            (dolist (key '(:steps :lisp :kept :scheme))
              (when (plist-member lesson key) (plist-put lesson key nil)))))))
    (setq course (plist-put course :id (horizon-course-fresh-id (or (plist-get course :id)
                                                                    (plist-get course :title)))))
    (horizon-course-write course)
    (horizon-course (plist-get course :id))))

;;;; The introduction of a course

(defconst horizon-introduction-figures '(chart drawing flow graph heat plot scene timeline)
  "The parts that count as a picture in the introduction of a course.")

(defun horizon-introduction-checked (tree)
  "TREE, the introduction of a course, as it may be shown, or nil.
Emacs Lisp is never run from it: it is something to read.  The names the
check gave to its nameless parts are taken off again, since it is shown
inside a view whose parts get such names too."
  (let* ((horizon-ui-allow-lisp nil)
         (checked (car (horizon-ui-check (copy-tree tree)))))
    (when checked
      (horizon-ui-walk
       checked
       (lambda (node)
         (when-let* ((id (horizon-ui-id node))
                     ((string-match-p (format "\\`%s-[0-9]+\\'" (horizon-ui-type node)) id)))
           (plist-put node :id nil))))
      checked)))

(defun horizon-introduction--words (node)
  "How many words the learner reads in NODE itself, not in its children.
The words of a text, a heading or a callout, and those in the rows of a
table, the items of terms and of steps, the label and note of a number.
What a picture says it shows is for who has no pictures and is not read."
  (if (memq (horizon-ui-type node) horizon-introduction-figures) 0
    (let ((count 0))
      (cl-labels ((read (value)
                    (cond ((stringp value) (cl-incf count (length (split-string value))))
                          ;; A value that follows others, and a part in a
                          ;; property (it is walked by itself), are no words.
                          ((and (consp value) (memq (car value) '(:expr :lisp))))
                          ((and (consp value) (keywordp (car value)) (plist-get value :type)))
                          ((and (consp value) (keywordp (car value)))
                           (cl-loop for (_key item) on value by #'cddr do (read item)))
                          ((consp value) (mapc #'read value)))))
        (dolist (key '(:text :title :label :note :items :rows :columns))
          (read (horizon-ui-prop node key))))
      count)))

(defun horizon-introduction-problems (tree &optional kind)
  "What is wrong with TREE as the introduction of a course: sentences.
It is to be read and asks nothing yet.  KIND, a name from
`horizon-introduction-kinds', says how long it may be and whether it
needs a picture; without one it is the usual kind."
  (let* ((horizon-ui-allow-lisp nil) (words 0) problems figure exercise
         (kind (or (horizon-introduction-kind kind) (horizon-introduction-kind 'standard)))
         (range (or (plist-get kind :words) '(60 . 450))))
    (pcase-let ((`(,checked . ,wrong) (horizon-ui-check (copy-tree tree))))
      (if (null checked) (list "Its root is no part there is.")
        (dolist (problem wrong)
          (push (format "%s: %s." (car problem) (cdr problem)) problems))
        (let ((horizon-ui-draw-errors nil))
          (ignore-errors
            (horizon-ui-draw checked (list :width 80 :frontend 'terminal :state #'ignore
                                           :spots (list nil))))
          (dolist (failure horizon-ui-draw-errors)
            (push (format "Drawing %s." failure) problems)))
        (horizon-ui-walk
         checked
         (lambda (node)
           (let ((type (horizon-ui-type node)))
             (when (eq 'exercise (plist-get (horizon-ui-part type) :group)) (setq exercise type))
             (when (memq type horizon-introduction-figures) (setq figure t))
             (cl-incf words (horizon-introduction--words node)))))
        (when exercise
          (push (format "It holds an exercise (%s); nothing is asked in the introduction." exercise) problems))
        (unless (or figure (not (plist-get kind :figure)))
          (push (format "It has no picture; one of %s is to carry the central idea."
                        (mapconcat #'symbol-name horizon-introduction-figures ", "))
                problems))
        (when (< words (car range))
          (push (format "It is too short for what it is to be: %d words in its texts, at least %d are wanted."
                        words (car range))
                problems))
        (when (> words (cdr range))
          (push (format "It is too long for what it is to be: %d words in its texts, at most %d are wanted."
                        words (cdr range))
                problems))
        (nreverse problems)))))

;;;; What is wrong with a course

(defun horizon-lesson-prepare (lesson)
  "Run the Emacs Lisp LESSON brings along, which may define parts of its own.
What went wrong, as a sentence, or nil."
  (when-let* ((lisp (plist-get lesson :lisp))
              ((not (string-blank-p lisp))))
    (if (not horizon-ui-allow-lisp) "The lesson brings Emacs Lisp, which is switched off."
      (condition-case err
          (with-temp-buffer
            (insert lisp)
            (goto-char (point-min))
            (let (form)
              (while (setq form (ignore-error end-of-file (read (current-buffer))))
                (eval form t)))
            nil)
        (error (format "The lesson's Emacs Lisp fails: %s" (error-message-string err)))))))

(defun horizon-lesson-problems (lesson)
  "What is wrong with the steps of LESSON: a list of sentences.
The parts are checked, and what makes a lesson teach: exercises, early,
with feedback for every wrong option."
  (let* ((steps (plist-get lesson :steps)) (n 0)
         (problems (delq nil (list (horizon-lesson-prepare lesson))))
         (exercise-steps 0) first-exercise)
    (dolist (step steps)
      (cl-incf n)
      (pcase-let ((`(,tree . ,wrong) (horizon-ui-check (copy-tree step))))
        (if (null tree) (push (format "Step %d: its root is no part there is." n) problems)
          (dolist (problem wrong)
            (push (format "Step %d, %s: %s." n (car problem) (cdr problem)) problems))
          ;; Drawn once, so what fails only when drawn is found now.
          (let ((horizon-ui-draw-errors nil))
            (ignore-errors
              (horizon-ui-draw tree (list :width 80 :frontend 'terminal :state #'ignore
                                          :spots (list nil))))
            (dolist (failure horizon-ui-draw-errors)
              (push (format "Step %d, drawing %s." n failure) problems)))
          (let (has)
            (horizon-ui-walk
             tree
             (lambda (node)
               (when (eq 'exercise (plist-get (horizon-ui-part (horizon-ui-type node)) :group))
                 (setq has t)
                 (when (eq (horizon-ui-type node) 'pick)
                   (let ((options (horizon-ui-prop node :options)))
                     (unless (cl-some (lambda (o) (plist-get o :right)) options)
                       (push (format "Step %d: a pick has no right option." n) problems))
                     (when (cl-some (lambda (o) (and (not (plist-get o :right)) (not (plist-get o :why))))
                                    options)
                       (push (format "Step %d: a wrong option of a pick has no `why'." n) problems)))))))
            (when has
              (cl-incf exercise-steps)
              (unless first-exercise (setq first-exercise n)))))))
    (cond ((null steps) (push "The lesson has no steps." problems))
          ((= exercise-steps 0) (push "No step has an exercise: the learner only reads." problems))
          (t (when (and (= first-exercise 1) (cdr steps))
               (push "Step 1 holds an exercise. It is the opening: what the lesson is about and why it is worth having, shown with a figure or a small example, and nothing asked yet. The first exercise belongs in step 2 or 3."
                     problems))
             (when (> first-exercise 3)
               (push (format "The first exercise comes only in step %d; it belongs in step 2 or 3."
                             first-exercise)
                     problems))
             (when (< (* 2 exercise-steps) (length steps))
               (push (format "Only %d of %d steps have an exercise; more than half should."
                             exercise-steps (length steps))
                     problems))))
    (nreverse problems)))

(defun horizon-lesson-shape (lesson)
  "The shape of LESSON: per step, the kinds of parts in it that matter.
Two lessons of the same shape feel the same whatever they are about."
  (mapcar (lambda (step)
            (let (types)
              (horizon-ui-walk step (lambda (node)
                                      (unless (memq (horizon-ui-type node) '(stack row columns text heading))
                                        (push (horizon-ui-type node) types))))
              (or (nreverse types) '(text))))
          (plist-get lesson :steps)))

(defun horizon-shape-distance (a b)
  "How different the shapes A and B are, from 0 (the same) to 1.
Counted in steps that must change to get from one to the other."
  (let* ((la (length a)) (lb (length b))
         (row (number-sequence 0 lb)))
    (cl-loop for x in a for i from 1
             do (let ((previous row) (current (list i)))
                  (cl-loop for y in b for j from 1
                           do (push (min (1+ (car current)) (1+ (nth j previous))
                                         (+ (nth (1- j) previous) (if (equal x y) 0 1)))
                                    current))
                  (setq row (nreverse current))))
    (if (= 0 (max la lb)) 0.0 (/ (float (car (last row))) (max la lb)))))

(provide 'horizon-course)
;;; horizon-course.el ends here
