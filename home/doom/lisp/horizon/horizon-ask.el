;;; horizon-ask.el --- Ask about anything on screen  -*- lexical-binding: t; -*-

;;; Commentary:

;; Whatever is on screen can be asked about: a sentence, a bar of a
;; chart, an option, a line of code, an answer that was marked wrong.
;; The learner says only WHAT they want (an explanation, an example, a
;; picture, a test, or a question in their own words); everything else is
;; gathered here: the course and the lesson, the step as it is on screen,
;; what the learner answered, and the thing they point at.
;;
;; One conversation belongs to each lesson, so a later question builds on
;; the earlier ones.  The answer is composed from the same parts lessons
;; are made of and shown beside the lesson.  An answer worth keeping is
;; written into the course file, where it is there without a model.
;;
;; Ways in: `a' in a session (a menu of what to ask), a right click on
;; any place, Embark on a place, and `horizon-ask-this' in any buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui)
(require 'horizon-ui-draw)
(require 'horizon-ui-view)
(require 'horizon-ui-parts)
(require 'horizon-ui-exercise)
(require 'horizon-learner)
(require 'horizon-course)
(require 'horizon-author)
(require 'horizon-tutor)
(require 'horizon-prompt)
(require 'transient)

(declare-function evil-make-overriding-map "ext:evil-core")
(declare-function evil-define-key* "ext:evil-core")
(declare-function evil-visual-state-p "ext:evil-states")
(declare-function evil-exit-visual-state "ext:evil-states")
(declare-function evil-set-initial-state "ext:evil-core")
(declare-function horizon-ask-dispatch "horizon-ask")
(defvar horizon-session)
(defvar embark-target-finders)
(defvar embark-keymap-alist)
(defvar embark-general-map)

(defgroup horizon-ask nil "Asking about what is on screen." :group 'horizon)

(defcustom horizon-ask-kinds
  '((explain "e" "Explain this"
             "Explain this to me: what it means here and why it is so.")
    (simpler "s" "Say it more simply"
             "Say this more simply, with everyday words and one small instance. Assume I lost the thread.")
    (deeper "d" "Go deeper"
            "Go deeper into this than the lesson does: what lies behind it, where it stops holding, what an expert would add.")
    (example "x" "Another example"
             "Give me another worked example of exactly this, different from the ones on screen.")
    (picture "v" "Show it as a picture"
             "Show this as a picture: a chart, plot, graph, flow, timeline, heat map or table, whichever carries it best. Bind it to an input where one thing depends on another, so that I can move something and see.")
    (why "w" "Why is it so, or why was I wrong"
         "Say why this is right or wrong. If I answered, name the mistake behind my answer.")
    (test "t" "Test me on this"
          "Test me on exactly this with one or two exercises I have not seen, each with hints and an explanation.")
    (own "q" "Ask in my own words" nil))
  "What can be asked: a name, a key, words for menus, and what the model is told.
The last is nil where the learner types the question."
  :type '(repeat (list symbol string string (choice (const nil) string))))

(defcustom horizon-ask-width 0.44
  "How much of the frame the answers take, beside what was asked about."
  :type 'number)

(defvar horizon-ask-buffer "*horizon-ask*")

(defvar horizon-ask--threads (make-hash-table :test #'equal)
  "The conversations: a key to a plist :turns :at :course :lesson :title.
A turn is a plist :question :about :tree :text :kept :step :waiting :failed.
They are written to a file and are there again in the next Emacs.")

(defvar-local horizon-ask--shown nil "The conversation this buffer shows.")
(defvar-local horizon-ask--turn nil "What tells the turn shown from the others.")

;;;; What is known without asking

(defun horizon-ask--screen (tree)
  "TREE as the text the learner has in front of them, answers and all."
  (let* ((horizon-ui-draw-errors nil)
         (lines (ignore-errors
                  (horizon-ui-draw tree (list :width 78 :frontend 'terminal :spots (list nil)
                                              :state (horizon-ui--state-function))))))
    (string-trim (mapconcat (lambda (line) (string-trim-right (substring-no-properties line))) lines "\n"))))

(defun horizon-ask--cut (text limit)
  (if (> (length text) limit) (concat (substring text 0 limit) " […]") text))

(defun horizon-ask--answers (tree)
  "What the learner did with the exercises in TREE, as lines for the model.
The second value says whether one of them is still open."
  (let (lines open)
    (dolist (node (horizon-ui-exercises tree))
      (let* ((id (horizon-ui-id node))
             (value (horizon-ui-held id))
             (checked (horizon-ui-exercise-checked-p id)))
        (unless checked (setq open t))
        (push (format "- %s \"%s\": %s"
                      (horizon-ui-type node)
                      (horizon-ask--cut (format "%s" (or (horizon-ui-prop node :prompt) id)) 90)
                      (cond (checked (format "answered %S, credit %s of 1" value
                                             (horizon-ui-exercise-credit id)))
                            (value (format "holds %S, not checked yet" value))
                            (t "not answered yet")))
              lines)))
    (cons (and lines (string-join (nreverse lines) "\n")) open)))

(defun horizon-ask--place-words (place)
  "What PLACE is, for the model."
  (when place
    (let ((node (and horizon-ui--index (gethash (plist-get place :node) horizon-ui--index))))
      (string-join
       (delq nil
             (list (format "Named: %s" (or (plist-get place :title) "(no name)"))
                   (when-let* ((info (plist-get place :info))) (format "Says: %s" info))
                   (when-let* ((text (plist-get place :text)))
                     (unless (equal text (plist-get place :info)) (format "Text: %s" text)))
                   (when node
                     (format "It is part of this `%s` part:\n%s" (horizon-ui-type node)
                             (horizon-ask--cut (horizon-ui-write-json node) 2500)))))
       "\n"))))

(defun horizon-ask--place-name (place)
  "PLACE in a few words for the learner: what it is called and what it says."
  (when place
    (let ((title (plist-get place :title)) (info (plist-get place :info)))
      (horizon-ask--cut
       ;; Plain words: keys were tied together with blanks that do not break.
       (replace-regexp-in-string
        (string #xa0) " "
        (substring-no-properties
         (horizon-ui-markup (cond ((and title info (not (string-empty-p info))) (format "%s: %s" title info))
                                  (title) (info) (t "This place")))))
       70))))

(defun horizon-ask--around ()
  "The lines around point in a buffer that is not Horizon's."
  (save-excursion
    (let ((start (progn (forward-line -12) (point)))
          (end (progn (forward-line 25) (point))))
      (horizon-ask--cut (buffer-substring-no-properties start end) 3000))))

(defun horizon-ask-context (&optional place text)
  "What is known about where the learner is, a plist.
PLACE is what they point at in a view; TEXT what they have selected
there, or what they point at elsewhere.  :key names the conversation,
:title is for the learner, :about is the thing in a few words, :where is
everything for the model, :open is non-nil while an exercise in sight is
not answered."
  (let ((context (horizon-ask--context place text)))
    ;; A selection in a view: the question is about these words, with
    ;; everything else known as before.
    (when (and text (derived-mode-p 'horizon-ui-view-mode))
      (setq context
            (plist-put context :about
                       (format "“%s”" (horizon-ask--cut
                                       (replace-regexp-in-string "[ \t\n]+" " " (string-trim text)) 50))))
      (setq context
            (plist-put context :where
                       (concat (plist-get context :where)
                               "\n\n# What the learner has selected on the screen\n"
                               "The question is about exactly these words:\n"
                               (horizon-ask--cut text 4000)))))
    context))

(defun horizon-ask--context (place text)
  "The context for PLACE and TEXT by where the learner is."
  (cond
   ;; A lesson or a review.
   ((and (boundp 'horizon-session) horizon-session (derived-mode-p 'horizon-ui-view-mode))
    (let* ((course (plist-get horizon-session :course))
           (lesson (plist-get horizon-session :lesson))
           (entry (car (plist-get horizon-session :queue)))
           (tree (or (plist-get entry :tree) horizon-ui--tree))
           (answers (horizon-ask--answers tree)))
      (list :key (list (plist-get course :id) (plist-get lesson :id))
            :course (plist-get course :id) :lesson (plist-get lesson :id)
            :step (plist-get entry :index)
            :title (or (plist-get lesson :title) "Review")
            :about (or (horizon-ask--place-name place)
                       (and entry (format "Step %s" (plist-get entry :index))) "This")
            :open (cdr answers)
            :profile (plist-get course :profile)
            :tutor (plist-get course :tutor)
            :where
            (string-join
             (delq nil
                   (list (format "Course: %s%s" (plist-get course :title)
                                 (if-let* ((topic (plist-get course :topic))) (format " (topic: %s)" topic) ""))
                         (when lesson
                           (format "Lesson: %s. Objective: %s" (plist-get lesson :title)
                                   (or (plist-get lesson :objective) "(none written)")))
                         (when-let* ((concepts (plist-get lesson :concepts)))
                           (format "Concepts of the lesson: %s" (string-join concepts ", ")))
                         (format "\n# The screen, as the learner sees it now\n%s"
                                 (horizon-ask--cut (horizon-ask--screen tree) 6000))
                         (when (car answers)
                           (format "\n# What the learner did on this screen\n%s" (car answers)))
                         (when place
                           (format "\n# What the learner points at\n%s" (horizon-ask--place-words place)))))
             "\n"))))
   ;; An answer of the tutor: the question goes on in its conversation,
   ;; with the screen the conversation started from.
   ((and (derived-mode-p 'horizon-ask-mode) horizon-ask--shown)
    (let ((thread horizon-ask--shown)
          (answers (horizon-ask--answers horizon-ui--tree)))
      (list :key (plist-get thread :key)
            :course (plist-get thread :course) :lesson (plist-get thread :lesson)
            :title (plist-get thread :title)
            :about (or (horizon-ask--place-name place) "Your answer")
            :open (cdr answers)
            :profile (plist-get thread :profile) :tutor (plist-get thread :tutor)
            :base (plist-get thread :base)
            :where (string-join
                    (delq nil
                          (list (plist-get thread :base)
                                (format "\n# Your last answer, as the learner sees it now\n%s"
                                        (horizon-ask--cut (horizon-ask--screen horizon-ui--tree) 4000))
                                (when (car answers)
                                  (format "\n# What the learner did with it\n%s" (car answers)))
                                (when place
                                  (format "\n# What the learner points at, in your answer\n%s"
                                          (horizon-ask--place-words place)))))
                    "\n"))))
   ;; Another view made of parts: the home, an overview.
   ((derived-mode-p 'horizon-ui-view-mode)
    (let ((answers (horizon-ask--answers horizon-ui--tree))
          ;; A view is named by its first heading: each overview has a
          ;; conversation of its own.
          (title (or (catch 'found
                       (horizon-ui-walk horizon-ui--tree
                                        (lambda (node)
                                          (when (eq (horizon-ui-type node) 'heading)
                                            (throw 'found (horizon-ui-prop node :text)))))
                       nil)
                     (buffer-name))))
      (list :key (list 'view title)
            :title title
            :about (or (horizon-ask--place-name place) "This view")
            :open (cdr answers)
            :where (string-join
                    (delq nil
                          (list (format "# The screen, as the learner sees it now\n%s"
                                        (horizon-ask--cut (horizon-ask--screen horizon-ui--tree) 6000))
                                (when place
                                  (format "\n# What the learner points at\n%s"
                                          (horizon-ask--place-words place)))))
                    "\n"))))
   ;; Anything else in Emacs.
   (t
    (list :key (list 'buffer (buffer-name))
          :title (buffer-name)
          :about (horizon-ask--cut (string-trim (or text (thing-at-point 'symbol t) (buffer-name))) 60)
          :where (format "The learner is in the Emacs buffer \"%s\" (%s)%s.\n\n# What they point at\n%s\n\n# The lines around it\n%s"
                         (buffer-name) major-mode
                         (if buffer-file-name (format ", a file named %s" (file-name-nondirectory buffer-file-name)) "")
                         (or text (thing-at-point 'symbol t) "(nothing in particular)")
                         (horizon-ask--around))))))

;;;; Conversations

(defcustom horizon-ask-remembered '(150 . 30)
  "How much of what was asked stays from one Emacs to the next.
A cons of how many conversations, the ones last added to, and how many
turns of each, the last ones."
  :type '(cons integer integer))

(defvar horizon-ask--loaded nil "The file the conversations were read from.")

(defun horizon-ask--file () (expand-file-name "asked.eld" horizon-state-directory))

(defun horizon-ask--load ()
  "Read the conversations of earlier days, once for the place they are kept in."
  (let ((file (horizon-ask--file)))
    (unless (equal file horizon-ask--loaded)
      (setq horizon-ask--loaded file)
      (clrhash horizon-ask--threads)
      (dolist (thread (and (file-readable-p file)
                           (ignore-errors
                             (with-temp-buffer
                               (insert-file-contents file)
                               (read (current-buffer))))))
        (when (and (consp thread) (plist-get thread :key))
          (puthash (plist-get thread :key) thread horizon-ask--threads))))))

(defun horizon-ask--save ()
  "Write the conversations down, whole or not at all: what was answered,
not what still waits, and nothing that belongs to this Emacs only."
  (let* ((threads (sort (hash-table-values horizon-ask--threads)
                        (lambda (a b) (> (or (plist-get a :changed) 0) (or (plist-get b :changed) 0)))))
         (kept (cl-loop for thread in (seq-take threads (car horizon-ask-remembered))
                        for turns = (last (cl-remove-if (lambda (turn) (plist-get turn :waiting))
                                                        (plist-get thread :turns))
                                          (cdr horizon-ask-remembered))
                        when turns
                        collect (append (list :turns turns :at (1- (length turns)))
                                        (cl-loop for (key value) on thread by #'cddr
                                                 unless (memq key '(:turns :at :origin))
                                                 append (list key value)))))
         (file (horizon-ask--file))
         (print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
    (make-directory horizon-state-directory t)
    (let ((temp (make-temp-file (expand-file-name "asked" horizon-state-directory))))
      (with-temp-file temp (prin1 kept (current-buffer)) (insert "\n"))
      (rename-file temp file t))))

(defun horizon-ask--thread (context)
  "The conversation CONTEXT belongs to; a new one starts with what was kept."
  (horizon-ask--load)
  (let ((key (plist-get context :key)))
    (or (gethash key horizon-ask--threads)
        (puthash key
                 (list :key key :title (plist-get context :title)
                       :course (plist-get context :course) :lesson (plist-get context :lesson)
                       :at 0
                       :turns (when-let* ((course (and (plist-get context :course)
                                                       (horizon-course (plist-get context :course))))
                                          (lesson (horizon-course-lesson course (plist-get context :lesson))))
                                (mapcar (lambda (kept) (append (list :kept t) (copy-sequence kept)))
                                        (plist-get lesson :kept))))
                 horizon-ask--threads))))

(defun horizon-ask--tree-words (tree)
  "TREE as plain words, for the model to remember what it answered."
  (with-temp-buffer
    (setq horizon-ui--values (make-hash-table :test #'equal))
    (horizon-ask--cut (horizon-ask--screen tree) 1500)))

(defun horizon-ask--earlier (thread)
  "The turns of THREAD so far as text for the model, the last four in full."
  (let* ((turns (cl-remove-if (lambda (turn) (or (plist-get turn :waiting) (plist-get turn :failed)))
                              (plist-get thread :turns)))
         (recent (last turns 4)))
    (when recent
      (mapconcat (lambda (turn)
                   (format "The learner asked about \"%s\": %s\nYou answered:\n%s"
                           (or (plist-get turn :about) "") (plist-get turn :question)
                           (or (plist-get turn :text)
                               (and (plist-get turn :tree) (horizon-ask--tree-words (plist-get turn :tree)))
                               "")))
                 recent "\n\n"))))

;;;; The model

(defun horizon-ask--system (context)
  "What the tutor is told for CONTEXT.
What is the same for every question comes first, and is most of it (the
catalog): the model reads that from its cache from the second question on,
whoever the tutor is and whatever is on the screen.  What belongs to this
tutor, this learner and this moment comes last."
  (concat
   "You are the tutor of one learner in Horizon, a learning environment inside Emacs. The learner stopped at something on their screen and asks about it. You are given the screen, what they did on it, the thing they point at, and what the two of you said before.

Answer what is asked, about THAT thing, for THIS learner:
- Stay with what they point at. Do not retell the lesson.
- What fits on one screen: a few short text parts at most, each one idea, at most about sixty words.
- Compose the answer from the parts in the catalog below. Where a picture carries it, use a figure; for things side by side a table; for code a code part. Bind a figure to an input with an expression where one thing depends on another.
- When asked to test, give one or two exercises, each with `concept`, one or two `hints` and an `explain`. Never an exercise that is already on the screen.
- Build on what you said before in this conversation; do not repeat it.
- Write to the learner directly and plainly. No praise, no exclamation marks, no offer of more help at the end.
"
   "\n" horizon-author--expressions
   (if horizon-author-lisp (concat "\n\n" horizon-author--lisp) "")
   "\n\nJSON: {\"answer\": {\"type\": \"stack\", \"children\": [ … ]}}\nA node is {\"type\": NAME, \"id\": optional, …its properties…, \"children\": [nodes] for parts that hold children}.\n\n"
   horizon-author--json-only
   "\n\n# The catalog of parts\n\n"
   (horizon-ui-catalog)
   ;; Who answers: a tutor with a name and things it knows, or the plain
   ;; one with the manner the learner wished.
   (if-let* ((persona (horizon-tutor-persona (plist-get context :tutor)))
             ((not (string-blank-p persona))))
       (concat "\n\n# Who you are for this learner\n\n" persona)
     "")
   (if (plist-get context :open)
       "\n\n# Now\n\nAn exercise on the screen is NOT answered yet. Do not give its answer away and do not say which option is right or wrong: help the learner get there, with the idea behind it or a parallel case."
     "")
   (if-let* ((profile (plist-get context :profile)))
       (format "\n\nWhat is known about the learner: %s" (horizon-ask--cut (format "%s" profile) 1200))
     "")))

(defun horizon-ask--prompt (context thread question)
  (string-join
   (delq nil
         (list (plist-get context :where)
               (when-let* ((earlier (horizon-ask--earlier thread)))
                 (concat "\n# Earlier in this conversation\n" earlier))
               (concat "\n# What the learner asks now\n" question)))
   "\n"))

(defun horizon-ask--answer-tree (json text)
  "The tree in the answer JSON; a plain text part with TEXT when there is none."
  (let* ((horizon-ui-allow-lisp horizon-author-lisp)
         (node (and json (or (horizon-author--get json 'answer) (and (assq 'type json) json))))
         (tree (and node (assq 'type node)
                    (ignore-errors (car (horizon-ui-check (horizon-ui-from-json node)))))))
    (or tree
        (and (stringp text) (not (string-blank-p text))
             (list :type 'text :id "answer-text" :props (list :text (string-trim text)))))))

;;;; Asking

(defun horizon-ask--kind (kind) (assq kind horizon-ask-kinds))

(defun horizon-ask--focused ()
  "What the cursor is on: a place, or the part that wrote the text there.
Not a place that is only a way on (Continue)."
  (when (derived-mode-p 'horizon-ui-view-mode)
    (when-let* ((place (or (horizon-ui-focused)
                           (and (< (point) (point-max)) (horizon-ui-part-at (point))))))
      (unless (string-prefix-p "horizon-" (format "%s" (plist-get place :node))) place))))

(defun horizon-ask--selection ()
  "The text selected in a view, or nil.  The selection is given up:
what was selected has been taken."
  (when (derived-mode-p 'horizon-ui-view-mode)
    (when-let* ((text (horizon-ui-selection)))
      (if (and (bound-and-true-p evil-local-mode) (fboundp 'evil-visual-state-p)
               (evil-visual-state-p))
          (evil-exit-visual-state)
        (deactivate-mark))
      text)))

(defun horizon-ask-about (kind &optional place text)
  "Ask the tutor in the way KIND about PLACE, or about TEXT in any buffer.
KIND is a name from `horizon-ask-kinds'.  Without PLACE it is about what
the keyboard is on, or the whole of what is shown."
  (let* ((text (or text (horizon-ask--selection)))
         (place (or place (horizon-ask--focused)))
         (entry (or (horizon-ask--kind kind) (user-error "Nothing known to ask as %s" kind)))
         (context (horizon-ask-context place text))
         (question (or (nth 3 entry)
                       (let ((typed (horizon-prompt-read (format "Ask about %s: " (plist-get context :about)))))
                         (if (string-blank-p typed) (user-error "Nothing asked") typed))))
         (thread (horizon-ask--thread context))
         (turn (list :question (if (nth 3 entry) (nth 2 entry) question)
                     :about (plist-get context :about) :step (plist-get context :step)
                     :waiting t :started (float-time)))
         (origin (current-buffer)))
    ;; Sent first: when nothing can be sent, nothing is shown as waiting.
    (horizon-author-send
             (horizon-ask--prompt context thread question)
             (horizon-ask--system context)
             (lambda (answer why)
               (let* ((json (horizon-author--json answer))
                      (tree (horizon-ask--answer-tree json answer)))
                 (cl-remf turn :waiting)
                 (if tree (setq turn (plist-put turn :tree tree))
                   (setq turn (plist-put turn :failed (or why "the answer could not be read"))))
                 (horizon-ask--replace thread turn)
                 (plist-put thread :changed (float-time))
                 (when tree (ignore-errors (horizon-ask--save)))
                 (horizon-log :what 'asked :kind kind :course (plist-get context :course)
                              :lesson (plist-get context :lesson) :step (plist-get context :step)
                              :ok (and tree t)
                              :seconds (round (- (float-time) (plist-get turn :started))))
                 (horizon-ask--show thread)
                 (unless (get-buffer-window horizon-ask-buffer)
                   (message "Horizon: the answer about %s is there (%s)" (plist-get turn :about)
                            (substitute-command-keys "\\[horizon-ask-earlier]"))))))
    (unless (derived-mode-p 'horizon-ask-mode)
      (plist-put thread :origin origin)
      ;; What a question asked from inside an answer is told again.
      (plist-put thread :base (plist-get context :where))
      (plist-put thread :profile (plist-get context :profile))
      (plist-put thread :tutor (plist-get context :tutor)))
    (plist-put thread :turns (append (plist-get thread :turns) (list turn)))
    (plist-put thread :at (1- (length (plist-get thread :turns))))
    ;; An answer that came at once was not in the conversation when it came.
    (when (plist-get turn :tree) (ignore-errors (horizon-ask--save)))
    (horizon-ask--show thread)))

(defun horizon-ask--replace (thread turn)
  "Put TURN in THREAD where the turn with the same start waits."
  (plist-put thread :turns
             (mapcar (lambda (old) (if (equal (plist-get old :started) (plist-get turn :started)) turn old))
                     (plist-get thread :turns))))

;;;; The view of a conversation


(defun horizon-ask--turn-tree (thread)
  "The view of the turn THREAD is at."
  (let* ((turns (plist-get thread :turns))
         (at (max 0 (min (or (plist-get thread :at) 0) (1- (length turns)))))
         (turn (nth at turns)))
    `(:type stack :id "ask-root"
      :children
      ((:type text :id "ask-where"
        :props (:text ,(format "%s  ·  %s  ·  %d of %d%s" (horizon-tutor-label (plist-get thread :tutor))
                               (or (plist-get thread :title) "")
                               (if turns (1+ at) 0) (length turns)
                               (if (plist-get turn :kept) "  ·  kept" ""))
                :tone plain))
       ,@(cond
          ((null turn)
           '((:type callout :id "ask-empty"
              :props (:tone note :title "Nothing asked yet"
                      :text "Put the keyboard or the mouse on anything and ask about it."))))
          (t
           `((:type callout :id "ask-question"
              :props (:tone question :title ,(format "%s" (or (plist-get turn :about) "This"))
                      :text ,(format "%s" (plist-get turn :question))))
             ,(cond ((plist-get turn :waiting)
                     `(:type callout :id "ask-waiting"
                       :props (:tone note :title ,(format "%s is thinking"
                                                           (horizon-tutor-label (plist-get thread :tutor)))
                               :text "The answer appears here. You can go on with the lesson meanwhile.")))
                    ((plist-get turn :failed)
                     `(:type callout :id "ask-failed"
                       :props (:tone warning :title "No answer came"
                               :text ,(format "%s" (plist-get turn :failed)))))
                    (t (plist-get turn :tree))))))))))

(defun horizon-ask--bar ()
  (let* ((thread horizon-ask--shown)
         (turns (plist-get thread :turns))
         (turn (nth (or (plist-get thread :at) 0) turns)))
    (append
     (when (and turn (not (plist-get turn :waiting)))
       (list (list "a" "ask on" #'horizon-ask "ask more: about a place here, or about the answer")))
     (when (and turn (plist-get turn :tree) (not (plist-get turn :kept)) (plist-get thread :lesson))
       (list (list "K" "keep" #'horizon-ask-keep "write this answer into the course, to have it without a model")))
     (when (cdr turns)
       (list (list "[" "earlier" #'horizon-ask-back "the answer before")
             (list "]" "later" #'horizon-ask-forth "the answer after")))
     (list (list "q" "close" #'horizon-ask-close "close the answers; the conversation stays")))))

(defvar horizon-ask-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map horizon-ui-view-mode-map)
    (define-key map (kbd "a") #'horizon-ask)
    (define-key map (kbd "K") #'horizon-ask-keep)
    (define-key map (kbd "[") #'horizon-ask-back)
    (define-key map (kbd "]") #'horizon-ask-forth)
    (define-key map (kbd "q") #'horizon-ask-close)
    map)
  "Keys where the answers are.")

(define-derived-mode horizon-ask-mode horizon-ui-view-mode "Horizon-Ask"
  "The answers of the tutor, one at a time.
\\{horizon-ask-mode-map}")

(with-eval-after-load 'evil
  (evil-set-initial-state 'horizon-ask-mode 'normal)
  (evil-make-overriding-map horizon-ask-mode-map 'normal)
  ;; With something selected in any view, a asks about the selection.
  (evil-define-key* 'visual horizon-ui-view-mode-map (kbd "a") #'horizon-ask))
(with-eval-after-load 'evil-snipe
  (when (boundp 'evil-snipe-disabled-modes)
    (add-to-list 'evil-snipe-disabled-modes 'horizon-ask-mode)))

(defun horizon-ask--show (thread)
  "Show THREAD beside what was asked about, without taking the keyboard away."
  (let ((buffer (get-buffer-create horizon-ask-buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'horizon-ask-mode) (horizon-ask-mode))
      (setq horizon-ask--shown thread)
      (setq horizon-ui-host
            (list :bar #'horizon-ask--bar
                  :title (lambda () "Ask")
                  :menu (lambda (place) (horizon-ask-menu place))))
      (display-buffer buffer
                      `((display-buffer-reuse-window display-buffer-in-side-window)
                        (side . right) (window-width . ,horizon-ask-width)))
      ;; The same answer shown again (kept, say) stays as the learner left it.
      (let* ((turn (nth (or (plist-get thread :at) 0) (plist-get thread :turns)))
             (mark (list (plist-get thread :key) (plist-get thread :at)
                         (plist-get turn :waiting) (plist-get turn :failed)))
             (same (equal mark horizon-ask--turn)))
        (setq horizon-ask--turn mark)
        (if same
            (let ((focus horizon-ui--focus))
              (horizon-ui-set-tree (horizon-ask--turn-tree thread))
              (setq horizon-ui--focus focus)
              (horizon-ui-render))
          (clrhash horizon-ui--values)
          (horizon-ui-set-tree (horizon-ask--turn-tree thread))
          (goto-char (point-min))
          (when-let* ((window (get-buffer-window buffer))) (set-window-start window (point-min))))))
    buffer))

(defun horizon-ask--step (by)
  (let* ((thread (or horizon-ask--shown (user-error "No conversation here")))
         (count (length (plist-get thread :turns))))
    (plist-put thread :at (max 0 (min (1- count) (+ (or (plist-get thread :at) 0) by))))
    (horizon-ask--show thread)))

(defun horizon-ask-back () "Show the answer before." (interactive) (horizon-ask--step -1))
(defun horizon-ask-forth () "Show the answer after." (interactive) (horizon-ask--step 1))

(defun horizon-ask-close ()
  "Close the answers.  The conversation stays and is taken up again."
  (interactive)
  (when-let* ((window (get-buffer-window horizon-ask-buffer)))
    (let ((origin (plist-get (buffer-local-value 'horizon-ask--shown (get-buffer horizon-ask-buffer)) :origin)))
      (delete-window window)
      (when-let* ((back (and (buffer-live-p origin) (get-buffer-window origin)))) (select-window back)))))

(defun horizon-ask-earlier ()
  "Show the conversation that belongs to where you are."
  (interactive)
  (let ((thread (if (derived-mode-p 'horizon-ask-mode) horizon-ask--shown
                  (horizon-ask--thread (horizon-ask-context)))))
    (plist-put thread :origin (if (derived-mode-p 'horizon-ask-mode) (plist-get thread :origin) (current-buffer)))
    (select-window (get-buffer-window (horizon-ask--show thread)))))

(defun horizon-ask-keep ()
  "Write the answer shown into the course, where it is there without a model."
  (interactive)
  (let* ((thread (or (and (derived-mode-p 'horizon-ask-mode) horizon-ask--shown)
                     (horizon-ask--thread (horizon-ask-context))))
         (turn (nth (or (plist-get thread :at) 0) (plist-get thread :turns)))
         (course (and (plist-get thread :course) (horizon-course (plist-get thread :course))))
         (lesson (and course (horizon-course-lesson course (plist-get thread :lesson)))))
    (cond ((not (and turn (plist-get turn :tree))) (user-error "There is no answer to keep here"))
          ((plist-get turn :kept) (message "This answer is kept already"))
          ((null lesson) (user-error "This answer belongs to no lesson of a course"))
          (t
           (plist-put lesson :kept
                      (append (plist-get lesson :kept)
                              (list (list :question (plist-get turn :question) :about (plist-get turn :about)
                                          :step (plist-get turn :step) :tree (plist-get turn :tree)
                                          :at (format-time-string "%Y-%m-%d")))))
           (horizon-course-write course)
           (plist-put turn :kept t)
           (ignore-errors (horizon-ask--save))
           (horizon-ask--show thread)
           (message "Kept in \"%s\"" (plist-get lesson :title))))))

;;;; Ways in

(defvar horizon-ask--about nil "The place the menu of questions is about, or nil.")
(defvar horizon-ask--about-words "" "That place in a few words.")
(defvar horizon-ask--about-text nil "The text that was selected when the menu was opened, or nil.")

(defun horizon-ask-menu (place)
  "Entries for the menu of PLACE: everything that can be asked about it."
  (append
   (mapcar (lambda (kind)
             (cons (format "Ask: %s" (nth 2 kind))
                   (let ((name (car kind)))
                     (lambda () (horizon-ask-about name place)))))
           horizon-ask-kinds)
   (list (cons "Ask: Earlier answers" #'horizon-ask-earlier))))

(dolist (kind horizon-ask-kinds)
  (let ((name (car kind)))
    (defalias (intern (format "horizon-ask-%s" name))
      ;; The place a menu was opened on counts once; called by its name
      ;; the command is about what the keyboard is on.
      (lambda () (interactive)
        (horizon-ask-about name (prog1 horizon-ask--about (setq horizon-ask--about nil))
                           (prog1 horizon-ask--about-text (setq horizon-ask--about-text nil))))
      (format "Ask the tutor: %s.\nAbout the selection, what the cursor is on, or all that is shown."
              (nth 2 kind)))))

(defun horizon-ask (&optional place)
  "Ask the tutor about PLACE: what the cursor is on, or what is shown.
With text selected the question is about the selection.  Shows what can
be asked; the tutor is told by itself where you are, what is on screen
and what you answered."
  (interactive)
  (let* ((selected (horizon-ask--selection))
         (place (or place (horizon-ask--focused)))
         (about (cond (selected (format "“%s”" (replace-regexp-in-string "[ \t\n]+" " " selected)))
                      (place (horizon-ask--place-name place))
                      ((derived-mode-p 'horizon-ui-view-mode) "what is shown")
                      (t (or (thing-at-point 'symbol t) (buffer-name))))))
    (setq horizon-ask--about place
          horizon-ask--about-text selected
          horizon-ask--about-words (horizon-ask--cut (format "%s" about) 60))
    (horizon-ask-dispatch)))

;; The menu of questions is made from `horizon-ask-kinds' as it is when
;; this file is loaded.
(eval
 `(transient-define-prefix horizon-ask-dispatch ()
    "What can be asked about the place the keyboard is on."
    [[:description (lambda () (format "Ask about: %s" horizon-ask--about-words))
      ,@(mapcar (lambda (kind)
                  (list (nth 1 kind) (nth 2 kind) (intern (format "horizon-ask-%s" (car kind)))))
                horizon-ask-kinds)]
     ["Answers"
      ("a" "Earlier answers" horizon-ask-earlier)
      ("K" "Keep the answer shown" horizon-ask-keep)]])
 t)

;;;###autoload
(defun horizon-ask-this (text)
  "Ask the tutor about TEXT from any buffer: the region, or what is at point.
The buffer, its kind and the lines around are told along."
  (interactive
   (list (if (use-region-p) (buffer-substring-no-properties (region-beginning) (region-end))
           (horizon-prompt-read "Ask Horizon about: " (thing-at-point 'symbol t)))))
  (let ((kind (intern (completing-read
                       (format "Ask about %s: " (horizon-ask--cut (string-trim text) 40))
                       (mapcar (lambda (kind) (symbol-name (car kind))) horizon-ask-kinds) nil t nil nil "explain"))))
    (horizon-ask-about kind nil text)))

;;;; Embark

(defun horizon-ask-embark-target ()
  "The place at point in a view of parts, as a target for Embark."
  (when (derived-mode-p 'horizon-ui-view-mode)
    (when-let* ((place (or (get-text-property (point) 'horizon-ui-place) (horizon-ui-focused)
                           (and (< (point) (point-max)) (horizon-ui-part-at (point))))))
      (setq horizon-ask--about place)
      `(horizon-place ,(format "%s" (or (plist-get place :title) "place")) ,(point) . ,(min (point-max) (1+ (point)))))))

(defvar horizon-ask-embark-map
  (let ((map (make-sparse-keymap)))
    (dolist (kind horizon-ask-kinds)
      (define-key map (kbd (nth 1 kind)) (intern (format "horizon-ask-%s" (car kind)))))
    (define-key map (kbd "a") #'horizon-ask-earlier)
    map)
  "What Embark offers on a place of a view: everything that can be asked.")

(with-eval-after-load 'embark
  (add-to-list 'embark-target-finders #'horizon-ask-embark-target)
  (add-to-list 'embark-keymap-alist '(horizon-place . horizon-ask-embark-map))
  ;; On anything else Embark finds (a symbol, a region, a file, a link).
  (define-key embark-general-map (kbd "H") #'horizon-ask-this))

(provide 'horizon-ask)
;;; horizon-ask.el ends here
