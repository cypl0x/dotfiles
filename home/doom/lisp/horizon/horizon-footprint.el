;;; horizon-footprint.el --- With what a course and its lessons were made -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A course is made by requests to a model: its plan, its introduction,
;; each lesson, each change, each answer of the tutor.  This view says
;; with what each was made: which model, how hard it thought, when, how
;; long it took, how much it read and wrote, and, word for word, what was
;; sent: Horizon's instructions (the system prompt), the request itself
;; (the prompt) and what was told about the learner.
;;
;; The numbers come from the log, which has them for every request since
;; requests are noted with their course.  The texts are kept since
;; `horizon-author-keep-texts' exists, each once however often it was sent
;; (the instructions for a lesson are the same for every lesson).  For a
;; lesson that is not composed yet the view shows what would be sent now.
;;
;; `horizon-footprint' shows it for a course; from within a lesson it
;; opens at that lesson.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)
(require 'horizon-course)
(require 'horizon-author)
(require 'horizon-views)
(require 'horizon-usage)

(defvar horizon-session)

(defvar horizon-footprint--course nil
  "The id of the course `horizon-footprint' showed last.")
(defvar horizon-footprint--lesson nil
  "The id of the lesson `horizon-footprint' is to open at, or nil.")

(defconst horizon-footprint-buffer "*horizon-sent*"
  "The buffer a text that was sent is read in.")

(defconst horizon-footprint--texts
  '((:prompt "The request" "the prompt: what was asked for, with what Horizon knew that bears on it")
    (:instructions "The instructions" "the system prompt: what Horizon tells the model about the work and the form of the answer")
    (:about "About you" "what was told about you: what you said about yourself and what was noted"))
  "The texts of a request: the key, its name, and what it is.")

;;;; What is known

(defun horizon-footprint-requests (course)
  "The requests the log has for COURSE, the oldest first.
Each is an event of the log, with its lesson where that can be told."
  (let ((id (plist-get course :id)))
    (sort (seq-filter (lambda (request) (equal (plist-get request :course) id))
                      (horizon-usage--placed (horizon-log-events)))
          (lambda (a b) (< (or (plist-get a :time) 0) (or (plist-get b :time) 0))))))

(defun horizon-footprint--effort (request)
  "How hard the model thought for REQUEST, in words."
  (let ((effort (plist-get request :effort)))
    (if effort (format "%s" effort) "as the model comes")))

(defun horizon-footprint--line (request)
  "REQUEST in one line: what it was for, by which model, when, what it took."
  (let ((input (plist-get request :input)) (cached (plist-get request :cached)))
    (string-join
     (delq nil
           (list (format "*%s*" (horizon-ui--sentence (or (plist-get request :purpose) "a request")))
                 (unless (plist-get request :ok)
                   (format "/failed%s/" (if-let* ((why (plist-get request :why))) (format ": %s" why) "")))
                 (horizon-model-label (plist-get request :model))
                 (format "effort %s" (horizon-footprint--effort request))
                 (format-time-string "%F %H:%M" (plist-get request :time))
                 (when-let* ((seconds (plist-get request :seconds)))
                   (concat (horizon--span seconds)
                           (if-let* ((first (plist-get request :first-token)))
                               (format " (first word after %s)" (horizon--span first))
                             "")))
                 (when input
                   (format "%s in%s, %s out" (horizon--tokens input)
                           (if (and cached (> cached 0)) (format " (%s from the cache)" (horizon--tokens cached)) "")
                           (horizon--tokens (or (plist-get request :output) 0))))
                 (when-let* ((worth (plist-get request :equivalent)))
                   (format "worth %s" (horizon-usage-worth worth)))))
     "  ·  ")))

(defun horizon-footprint--buttons (texts about &optional would)
  "Buttons that show TEXTS, a plist of names under which texts are kept.
ABOUT says in words what they belong to.  WOULD is the id of a lesson
whose request was not sent yet: the texts are worked out when one is
asked for, and TEXTS only says which there are."
  (delq nil
        (mapcar
         (lambda (entry)
           (pcase-let ((`(,key ,label ,what) entry))
             (when-let* ((text (plist-get texts key)))
               `(:type button
                 :props (:label ,label :tone plain
                         :action ,(if would
                                      `(emit footprint would ,would ,key ,(format "%s of %s" label about))
                                    `(emit footprint text ,text ,(format "%s of %s" label about)))
                         :does "shows it word for word, in a window below"
                         :info ,(format "%s: %s" label what))))))
         horizon-footprint--texts)))

(defun horizon-footprint--request-nodes (request about)
  "The part that shows REQUEST, in a list; ABOUT says in words what it was for."
  (let* ((texts (plist-get request :texts))
         (parts (plist-get request :parts))
         (buttons (horizon-footprint--buttons texts about)))
    `((:type stack :props (:gap 0)
       :children
       ((:type text :props (:text ,(horizon-footprint--line request)))
        ,(if buttons `(:type row :children ,buttons)
           `(:type text
             :props (:tone dim
                     :text ,(concat "What was sent was not kept"
                                    (if parts
                                        (format ": %s characters, about %s tokens."
                                                (horizon--tokens (horizon-usage--parts-size parts))
                                                (horizon--tokens (horizon-author-tokens
                                                                  (horizon-usage--parts-size parts))))
                                      "."))))))))))

(defun horizon-footprint--models (requests)
  "The models REQUESTS were answered by, each with how often, in words."
  (let (counts)
    (dolist (request requests)
      (let ((label (horizon-model-label (plist-get request :model))))
        (cl-incf (alist-get label counts 0 nil #'equal))))
    (if counts
        (mapconcat (lambda (entry) (format "%s (%d)" (car entry) (cdr entry)))
                   (sort counts (lambda (a b) (> (cdr a) (cdr b)))) ", ")
      "not known")))

(defun horizon-footprint--lesson-label (number lesson made)
  "The line of LESSON, the NUMBERth: its title and with what it was MADE.
MADE is the request that composed it last, or nil."
  (concat (format "%d. %s" number (plist-get lesson :title))
          (cond (made (format "  ·  %s  ·  effort %s  ·  %s"
                              (horizon-model-label (plist-get made :model))
                              (horizon-footprint--effort made)
                              (format-time-string "%F" (plist-get made :time))))
                ((horizon-lesson-ready-p lesson) "  ·  composed before requests were noted")
                (t "  ·  not composed yet"))))

;;;; The view

;;;###autoload
(defun horizon-footprint (&optional course lesson)
  "Show with what COURSE and its lessons were made.
The model, how hard it thought, when, how long, how much, and word for
word what was sent.  From within a lesson it opens at that lesson; with
LESSON, an id, at that one."
  (interactive
   (let* ((session (and (boundp 'horizon-session) horizon-session))
          (courses (horizon-courses)))
     (cond ((plist-get session :course)
            (list (plist-get session :course) (plist-get (plist-get session :lesson) :id)))
           ((null courses) (user-error "There is no course yet"))
           ((null (cdr courses)) (list (car courses)))
           (t (let ((title (completing-read "Of what was made: "
                                            (mapcar (lambda (course) (plist-get course :title)) courses) nil t)))
                (list (cl-find title courses :key (lambda (course) (plist-get course :title)) :test #'equal)))))))
  (let* ((course (or course (and horizon-footprint--course (horizon-course horizon-footprint--course))
                     (car (horizon-courses))
                     (user-error "There is no course yet")))
         (lesson (or lesson (and (equal (plist-get course :id) horizon-footprint--course)
                                 horizon-footprint--lesson)))
         (requests (horizon-footprint-requests course))
         (lessons (horizon-course-lessons course))
         (title (plist-get course :title))
         (own (seq-filter (lambda (request) (null (plist-get request :lesson))) requests))
         (kept (cl-find-if (lambda (request) (plist-get request :texts)) requests))
         (next (cl-find-if-not #'horizon-lesson-ready-p lessons))
         (number 0))
    (setq horizon-footprint--course (plist-get course :id)
          horizon-footprint--lesson lesson)
    (horizon-views--show
     (format "Of what \"%s\" was made" title) #'horizon-footprint
     `((:type text
        :props (:tone dim
                :text ,(concat "Every request that made this course: the model, how hard it thought, when, how long it took and how much it read and wrote. The buttons show word for word what was sent."
                               (cond ((null requests)
                                      " The log knows no request for this course: it was made before requests were noted with their course, or it was taken in from a file.")
                                     ((null kept)
                                      " What was sent is kept word for word from now on; of what was made before, the numbers are known.")
                                     (t "")))))
       (:type table
        :props (:columns ("The course" "")
                :rows ,(delq nil
                             (list (list "Topic" (or (plist-get course :topic) title))
                                   (when-let* ((wishes (plist-get course :wishes))) (list "Wishes" wishes))
                                   (when-let* ((tutor (plist-get course :tutor)))
                                     (list "Tutor" (if (stringp tutor) tutor (format "%s" (or (plist-get tutor :name) tutor)))))
                                   (when (plist-get course :material) (list "Material" "handed over with the wish"))
                                   (list "Lessons" (format "%d, %d composed" (length lessons)
                                                           (cl-count-if #'horizon-lesson-ready-p lessons)))
                                   (list "Requests" (format "%d, %d of them kept word for word" (length requests)
                                                            (cl-count-if (lambda (request) (plist-get request :texts))
                                                                         requests)))
                                   (list "Models" (horizon-footprint--models requests))
                                   (when-let* ((file (plist-get course :file))) (list "File" (abbreviate-file-name file)))))))
       (:type row :children
        ((:type button :props (:label "What it took" :tone plain :action (emit course-usage ,(plist-get course :id))
                               :info "Tokens, time and worth of this course, lesson by lesson, as numbers and charts"))
         (:type button :props (:label "Another course…" :tone plain :action (emit footprint choose)
                               :info "Show with what another course was made"))
         (:type button :props (:label "Where the texts lie" :tone plain :action (emit footprint directory)
                               :info ,(format "Opens %s: each text that was sent, once, in a file named by what it says"
                                              (abbreviate-file-name (horizon-author-texts-directory)))))))
       ,@(when own
           `((:type heading :props (:level 2 :text "The course itself"))
             ,@(cl-loop for request in own
                        append (horizon-footprint--request-nodes
                                request (format "%s for \"%s\"" (or (plist-get request :purpose) "a request") title)))))
       (:type heading :props (:level 2 :text "Lesson by lesson"))
       ,@(mapcar
          (lambda (one)
            (let* ((id (plist-get one :id))
                   (all (seq-filter (lambda (request) (equal (plist-get request :lesson) id)) requests))
                   (made (car (last (seq-filter (lambda (request)
                                                  (and (plist-get request :ok)
                                                       (equal (plist-get request :purpose) "a lesson")))
                                                all)))))
              (cl-incf number)
              `(:type fold :id ,(format "footprint-%s" id)
                :props (:label ,(horizon-footprint--lesson-label number one made)
                        ;; Open: the lesson asked for, or else the next to compose.
                        :value ,(and (equal id (or lesson (plist-get next :id))) t))
                :children
                ,(or (cl-loop for request in all
                              append (horizon-footprint--request-nodes
                                      request (format "%s, lesson %d of \"%s\""
                                                      (or (plist-get request :purpose) "a request") number title)))
                     (if (and next (equal id (plist-get next :id)))
                         (horizon-footprint--would-nodes course one number)
                       `((:type text
                          :props (:tone dim
                                  :text ,(if (horizon-lesson-ready-p one)
                                             "The log has no request for this lesson."
                                           "Nothing was sent for it yet. What would be sent is shown for the next lesson to compose.")))))))))
          lessons)))))

(defun horizon-footprint--would (course lesson)
  "What would be sent now to compose LESSON of COURSE: a plist of texts.
:prompt, :instructions and :about.  Nothing is sent."
  (list :prompt (ignore-errors (horizon-author--lesson-prompt course lesson))
        :instructions (ignore-errors (horizon-author--lesson-system horizon-author-lisp))
        :about (when-let* ((parts (delq nil (list (horizon-about-text) (horizon-notebook-text)))))
                 (string-join parts "\n\n"))))

(defun horizon-footprint--would-nodes (course lesson number)
  "The parts that show what would be sent now for LESSON, NUMBERth of COURSE."
  (let* ((texts (horizon-footprint--would course lesson))
         (prompt (plist-get texts :prompt))
         (system (plist-get texts :instructions))
         (about (plist-get texts :about)))
    `((:type text
       :props (:text ,(format "It is the next lesson to compose. Sent now it would go to *%s*, effort %s: %s characters, about %s tokens, before the agent adds its own."
                              (horizon-model-label (horizon-model-id))
                              (if horizon-effort (format "%s" horizon-effort) "as the model comes")
                              (horizon--tokens (+ (length prompt) (length system) (length about)))
                              (horizon--tokens (horizon-author-tokens
                                                (+ (length prompt) (length system) (length about)))))))
      (:type row
       :children ,(horizon-footprint--buttons
                   texts
                   (format "lesson %d of \"%s\", as it would be sent now" number (plist-get course :title))
                   (plist-get lesson :id))))))

;;;; A text, word for word

(defvar horizon-footprint-text-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map "q" #'quit-window)
    map)
  "Keys where a text that was sent is read.")

(define-derived-mode horizon-footprint-text-mode special-mode "Horizon-Sent"
  "Where a text that was sent to the model is read, word for word.
\\{horizon-footprint-text-mode-map}"
  (setq-local truncate-lines nil)
  (visual-line-mode 1))

(defun horizon-footprint-show-text (text title)
  "Show TEXT, which is called TITLE, in a window below."
  (let ((buffer (get-buffer-create horizon-footprint-buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (unless (bolp) (insert "\n")))
      (horizon-footprint-text-mode)
      (goto-char (point-min))
      (setq header-line-format
            (format " %s  ·  %s characters, about %s tokens  ·  q closes" title
                    (horizon--tokens (length text))
                    (horizon--tokens (horizon-author-tokens (length text))))))
    (pop-to-buffer buffer '((display-buffer-reuse-window display-buffer-below-selected)
                            (window-height . 0.5)))
    buffer))

(defun horizon-footprint-emit (what &rest arguments)
  "Do WHAT was asked in the view, with ARGUMENTS.
`text' shows the text kept under a name; `would' one that would be sent
now for a lesson (its id, which text, what it is called); `choose'
another course; `directory' where the texts lie."
  (pcase what
    ('text (let ((text (horizon-author-kept-text (car arguments))))
             (if text (horizon-footprint-show-text text (cadr arguments))
               (message "Horizon: this text is not there any more (%s)"
                        (abbreviate-file-name (horizon-author-texts-directory))))))
    ('would (pcase-let* ((`(,id ,key ,title) arguments)
                         (course (horizon-course horizon-footprint--course))
                         (lesson (cl-find id (horizon-course-lessons course)
                                          :key (lambda (lesson) (plist-get lesson :id)) :test #'equal))
                         (text (plist-get (horizon-footprint--would course lesson) key)))
              (if text (horizon-footprint-show-text text title)
                (message "Horizon: it could not be worked out"))))
    ('choose (setq horizon-footprint--course nil horizon-footprint--lesson nil)
             (let ((horizon-session nil)) (call-interactively #'horizon-footprint)))
    ('directory (let ((directory (horizon-author-texts-directory)))
                  (make-directory directory t)
                  (dired directory)))))

(provide 'horizon-footprint)
;;; horizon-footprint.el ends here
