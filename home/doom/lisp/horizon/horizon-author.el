;;; horizon-author.el --- Courses composed by a model -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A course is made in three kinds of requests to a model:
;;
;; 1. *Intake*: from what the learner asked for, a few questions whose
;;    answers would change the course, and a few *probes*: real questions
;;    on the topic at rising levels, because what someone can answer says
;;    more than what they say they know.
;; 2. *Outline*: units and lessons, each lesson with an objective, the
;;    concepts it teaches, and an idea of how it could go.  It starts where
;;    the probes showed the learner stands.
;; 3. *Lessons*, one request each: the model composes the steps freely
;;    from the catalog of parts (`horizon-ui-catalog').  There is no
;;    template a lesson is poured into; the model is told what makes a
;;    lesson teach and which shapes the last lessons had, so that this one
;;    is shaped differently.  What comes back is checked against the parts
;;    and against those rules, drawn once, and sent back once with what
;;    was wrong.
;;
;; Requests go through `familiar', by its agent backend, so they run on the
;; subscription of the agent and never fall back to a paid interface
;; unnoticed.  Every lesson made is written into the course's file at once:
;; after that the course needs no connection.
;;
;; Every request is noted in the learner's log with how many problems the
;; answer had, whether the repair helped and how its shape differs from the
;; lessons before: whether composing freely works is measured, not assumed.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'horizon-course)
(require 'horizon-notebook)

(declare-function familiar-request "ext:familiar")
(declare-function familiar-agent-available-p "ext:familiar-agent")

(define-obsolete-variable-alias 'horizon-author-model 'horizon-model "2026-12-25")

(defcustom horizon-model nil
  "The model everything in Horizon is made and answered with.
Courses, lessons, icons, the tutor's answers: one place for all of them.
nil: the newest Opus, by the agent's own name for it (`opus'), which goes
on to a new version by itself.  Else the name of a model as the agent
takes it, one of `horizon-models' or any other.  `horizon-select-model'
sets and remembers it."
  :type '(choice (const :tag "The newest Opus" nil) symbol) :group 'horizon)

(defcustom horizon-effort nil
  "How hard the model thinks for Horizon: low, medium, high, xhigh or max.
nil leaves it to the agent.  `horizon-select-effort' sets and remembers it."
  :type '(choice (const :tag "As the agent does" nil)
                 (const low) (const medium) (const high) (const xhigh) (const max))
  :group 'horizon)

(defcustom horizon-models
  '((fable "Fable, the newest" "The most capable; slow, and it uses the subscription up soonest")
    (sonnet "Sonnet, the newest" "Fast; lighter lessons, quick answers")
    (haiku "Haiku, the newest" "Fastest; short answers, weak at composing")
    (claude-fable-5-2 "Fable 5.2" "This version and no later one")
    (claude-opus-5-6 "Opus 5.6" "This version and no later one")
    (claude-opus-5-5 "Opus 5.5" "The Opus before")
    (claude-sonnet-5-6 "Sonnet 5.6" "This version and no later one")
    (claude-haiku-5-5 "Haiku 5.5" "This version and no later one"))
  "The models `horizon-select-model' offers: a name, a label, a word on it.
The short names (`fable', `sonnet', `haiku', and `opus' when nothing is
chosen) are the agent's own: each means the newest version of its family,
so nothing here grows old when a new one comes."
  :type '(repeat (list symbol string string)) :group 'horizon)

(defconst horizon-efforts
  '((nil "As the agent does" "Nothing is asked for")
    (low "Low" "Quick, little thought")
    (medium "Medium" "A balance")
    (high "High" "Thorough")
    (xhigh "Very high" "More thorough, slower")
    (max "Most" "As hard as it can; slowest"))
  "How hard the model may think: a name, a label, a word on it.")

(defun horizon-model-id ()
  "The name of the model Horizon asks now."
  (or horizon-model 'opus))

(defun horizon-model-label (&optional model)
  "MODEL, or the one Horizon asks now, in words for the learner.
MODEL is a name as a symbol or, as the backend reports it, as a string,
which may say more than the name (a date, a window)."
  (let* ((id (or model (horizon-model-id)))
         (name (and id (format "%s" id))))
    (or (and (equal name "opus") "Opus, the newest")
        (nth 1 (assq (and name (intern name)) horizon-models))
        (and name (nth 1 (seq-find (lambda (entry) (string-prefix-p (symbol-name (car entry)) name))
                                   horizon-models)))
        name "none")))

(defcustom horizon-author-lisp t
  "Non-nil: the model may put Emacs Lisp into lessons and define parts.
With nil it composes from the parts there are and the expression language
only."
  :type 'boolean :group 'horizon)

(defcustom horizon-scopes
  '((quick 2 5 "a first grip on the topic")
    (standard 4 12 "a working knowledge")
    (deep 6 24 "a thorough command"))
  "How large a course is: a name, how many units, how many lessons, and what for."
  :type '(repeat (list symbol integer integer string)) :group 'horizon)

(defvar horizon-author-function #'horizon-author--familiar
  "Called with a prompt, a system prompt and a callback; the callback gets
the answer as text, or nil and a word on why.")

(defvar horizon-author-progress-functions nil
  "Called with a course and a sentence whenever something of it was made.")

;;;; Asking the model

(defvar horizon-author--requests nil
  "What the model was asked in this Emacs, newest first.
Each a plist: :what (in words), :state (`flying', `done' or `failed'),
:started, :model, :sent (characters), :written (characters of the answer
that came so far) and :first (when the first of them came); once it ended
also :seconds,
:first-token, :input, :output and :cached (tokens), :equivalent (what it
would cost at the prices of the paid interface), :why (it failed).
:parts is of what it was made, as `horizon-author-footprint' says it,
:texts the names under which what was sent is kept word for word (see
`horizon-author-keep-texts'), and :course the course it was for, if it
was for one, and :lesson its lesson.")

(defvar horizon-author-course nil
  "The id of the course the requests sent now are for, or nil.
Bound by what composes for a course; it holds for the requests their
answers set off as well.")

(defvar horizon-author-lesson-id nil
  "The id of the lesson the requests sent now are for, or nil.
Bound by what composes a lesson; a request sent from within a lesson (a
question to the tutor, an answer to be judged) is for that lesson without
it.  It holds for the requests their answers set off as well.")

(defvar horizon-session)

(defun horizon-author--where ()
  "(COURSE . LESSON), the ids of what a request sent now is for; either may be nil.
What composes says so itself; else it is the lesson this buffer shows."
  (if horizon-author-course (cons horizon-author-course horizon-author-lesson-id)
    (let ((session (and (boundp 'horizon-session) horizon-session)))
      (cons (plist-get (plist-get session :course) :id)
            (plist-get (plist-get session :lesson) :id)))))

(defvar horizon-author--parts nil
  "Of what the request being sent is made: see `horizon-author-footprint'.")

(defcustom horizon-author-keep-texts t
  "Which requests are kept word for word, as they were sent to the model.
Kept are Horizon's instructions (the system prompt), the request itself
(the prompt) and what was told about the learner.  They lie in
`horizon-author-texts-directory', each text once however often it was
sent, and `horizon-footprint' shows them with what they made."
  :type '(choice (const :tag "Every request" t)
                 (const :tag "The requests for a course" courses)
                 (const :tag "None" nil))
  :group 'horizon)

(defvar horizon-author--texts nil
  "The texts of the request being sent: a plist.
:prompt, :instructions (the system prompt as Horizon wrote it) and :about
(what is told about the learner, which is sent after the instructions).")

(defun horizon-author-texts-directory ()
  "Where what was sent is kept, each text in a file named by what it says."
  (expand-file-name "sent/" horizon-state-directory))

(defun horizon-author--keep-text (text)
  "Keep TEXT in a file named by what it says; the name, or nil without text."
  (when (and (stringp text) (not (string-empty-p text)))
    (let* ((text (encode-coding-string (substring-no-properties text) 'utf-8))
           (name (sha1 text))
           (file (expand-file-name name (horizon-author-texts-directory))))
      (unless (file-exists-p file)
        (make-directory (file-name-directory file) t)
        (let ((coding-system-for-write 'binary)) (write-region text nil file nil 'silent)))
      name)))

(defun horizon-author-kept-text (name)
  "The text kept under NAME, or nil when it is not there any more."
  (let ((file (and (stringp name) (string-match-p "\\`[0-9a-f]+\\'" name)
                   (expand-file-name name (horizon-author-texts-directory)))))
    (when (and file (file-readable-p file))
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8)) (insert-file-contents file))
        (buffer-string)))))

(defun horizon-author--keep-texts (prompt system)
  "Keep what is sent now, PROMPT with SYSTEM; the names of the texts, a plist.
:prompt, :instructions and :about, as `horizon-author--texts' has them.
Nil where `horizon-author-keep-texts' says that this one is not kept."
  (when (pcase horizon-author-keep-texts
          ('nil nil) ('courses horizon-author-course) (_ t))
    (ignore-errors
      (let ((texts (or horizon-author--texts (list :prompt prompt :instructions system))))
        (cl-loop for key in '(:prompt :instructions :about)
                 for name = (horizon-author--keep-text (plist-get texts key))
                 when name append (list key name))))))

(defun horizon-author-footprint (prompt system &optional about)
  "Of what a request is made, in characters: a plist.
:instructions is SYSTEM, what Horizon tells the model about the work;
:about is ABOUT, what the learner said about themselves; :material is what
of PROMPT is material handed over (files, a buffer); :words is the rest of
PROMPT, the wish and what Horizon knows that bears on it."
  (let ((material 0) (at 0) (prompt (or prompt "")))
    ;; Material is marked where it is put into a prompt.
    (while (setq at (text-property-any at (length prompt) 'horizon-part 'material prompt))
      (let ((end (or (text-property-not-all at (length prompt) 'horizon-part 'material prompt) (length prompt))))
        (cl-incf material (- end at))
        (setq at end)))
    (list :instructions (length system) :about (length about)
          :material material :words (- (length prompt) material))))

(defun horizon-author-tokens (characters)
  "About how many tokens CHARACTERS are: an estimate, four to a token."
  (ceiling (or characters 0) 4.0))

(defvar horizon-author-request-functions nil
  "Called with a request when it was sent, and again when it ended.
The request is one of `horizon-author--requests'.")

(defconst horizon-author--purposes
  '(("You compose one lesson" . "a lesson")
    ("You plan a course" . "the plan of a course")
    ("You prepare a course" . "the questions before a course")
    ("You write the introduction" . "the introduction of a course")
    ("You draw the icon" . "an icon")
    ("You are the tutor of one learner" . "an answer of the tutor")
    ("You are the tutor in a lesson" . "a judgement of an answer")
    ("You write study material" . "something to read")
    ("A learner describes a small figure" . "a mascot")
    ("A learner describes the tutor" . "a tutor")
    ("A learner introduces" . "what you said about yourself")
    ("You change the plan" . "a change to the plan of a course")
    ("You advise one learner" . "what could be learned next"))
  "How a request begins, and what it is called for the learner.")

(defun horizon-author--purpose (system)
  "What a request with the system prompt SYSTEM is for, in words."
  (or (cdr (seq-find (lambda (entry) (string-prefix-p (car entry) (or system ""))) horizon-author--purposes))
      "a request"))

(defun horizon-author--began (prompt system)
  "Note that PROMPT with SYSTEM is sent now; return the request."
  (let ((request (list :what (horizon-author--purpose system) :state 'flying :started (float-time)
                       :model (horizon-model-id) :sent (+ (length prompt) (length system))
                       :written 0 :first nil :effort horizon-effort
                       ;; How many others are under way: a model that serves
                       ;; several at once may serve each more slowly.
                       :beside (cl-count-if (lambda (other) (and (eq (plist-get other :state) 'flying)
                                                                 (not (plist-get other :local))))
                                            horizon-author--requests)
                       :parts (or horizon-author--parts (horizon-author-footprint prompt system))
                       :course horizon-author-course :lesson horizon-author-lesson-id
                       :texts (horizon-author--keep-texts prompt system))))
    (push request horizon-author--requests)
    (when-let* ((rest (nthcdr 199 horizon-author--requests))) (setcdr rest nil))
    (run-hook-with-args 'horizon-author-request-functions request)
    request))

(defun horizon-author--ended (request ok info)
  "Note that REQUEST ended, OK or not, with INFO as the backend reports."
  (let ((tokens (plist-get info :tokens)))
    (dolist (pair (list (cons :state (if ok 'done 'failed))
                        (cons :seconds (or (plist-get info :seconds) (- (float-time) (plist-get request :started))))
                        (cons :first-token (plist-get info :first-token))
                        (cons :input (plist-get tokens :input))
                        (cons :output (plist-get tokens :output))
                        (cons :cached (plist-get tokens :cached))
                        (cons :equivalent (plist-get info :equivalent))
                        (cons :why (and (not ok) (format "%s" (or (plist-get info :status) "no answer"))))))
      ;; In place: the views hold this very list.
      (plist-put request (car pair) (cdr pair)))
    (when-let* ((model (plist-get info :model))) (plist-put request :model model))
    (horizon-log :what 'request :purpose (plist-get request :what) :ok (and ok t)
                 :model (plist-get request :model) :seconds (plist-get request :seconds)
                 :input (plist-get request :input) :output (plist-get request :output)
                 :cached (plist-get request :cached) :equivalent (plist-get request :equivalent)
                 :first-token (plist-get request :first-token) :sent (plist-get request :sent)
                 :written (plist-get request :written) :beside (plist-get request :beside)
                 :effort (plist-get request :effort)
                 :parts (plist-get request :parts) :course (plist-get request :course)
                 :lesson (plist-get request :lesson) :texts (plist-get request :texts)
                 :why (plist-get request :why))
    (run-hook-with-args 'horizon-author-request-functions request)))

(defun horizon-author-usage (&optional requests)
  "What REQUESTS took altogether, a plist; without them, those of this Emacs.
:count, :flying, :failed, :seconds, :input, :output, :cached, :equivalent.
A request may also be an event of the log."
  (let ((count 0) (flying 0) (failed 0) (seconds 0.0) (input 0) (output 0) (cached 0) (equivalent 0.0))
    ;; Work of this machine is no request to the model: it is not counted here.
    (dolist (request (seq-remove (lambda (request) (or (null request) (plist-get request :local)))
                                 (or requests horizon-author--requests)))
      (cl-incf count)
      (pcase (plist-get request :state)
        ('flying (cl-incf flying))
        ('failed (cl-incf failed)))
      (when (and (plist-member request :ok) (not (plist-get request :ok))) (cl-incf failed))
      (cl-incf seconds (or (plist-get request :seconds) 0))
      (cl-incf input (or (plist-get request :input) 0))
      (cl-incf output (or (plist-get request :output) 0))
      (cl-incf cached (or (plist-get request :cached) 0))
      (cl-incf equivalent (or (plist-get request :equivalent) 0)))
    (list :count count :flying flying :failed failed :seconds seconds
          :input input :output output :cached cached :equivalent equivalent)))

(defun horizon-author-usual (what)
  "How many seconds the model usually takes for WHAT, or nil if none came yet.
WHAT is a request's :what; the middle one of the last twenty that came back."
  (let ((took (append
               (cl-loop for request in horizon-author--requests
                        when (and (equal what (plist-get request :what)) (eq (plist-get request :state) 'done)
                                  (numberp (plist-get request :seconds)))
                        collect (plist-get request :seconds))
               (cl-loop for event in (reverse (ignore-errors (horizon-log-events)))
                        when (and (eq (plist-get event :what) 'request) (equal what (plist-get event :purpose))
                                  (plist-get event :ok) (numberp (plist-get event :seconds)))
                        collect (plist-get event :seconds)))))
    (when took
      (let ((sorted (sort (seq-take took 20) #'<)))
        (nth (/ (length sorted) 2) sorted)))))

(defun horizon-author-waiting (&optional what)
  "The requests that wait for the model, oldest first; with WHAT, those for it."
  (reverse (seq-filter (lambda (request)
                         (and (eq (plist-get request :state) 'flying)
                              (or (null what) (equal what (plist-get request :what)))))
                       horizon-author--requests)))

(defun horizon-author-telling (request)
  "What the model does about REQUEST right now, in a few words."
  (let ((model (horizon-model-label (plist-get request :model)))
        (written (or (plist-get request :written) 0)))
    (cond
     ((plist-get request :local) "on this machine, without the model")
     ((zerop written) (format "%s thinks" model))
     (t
      (format "%s has written %s characters" model
              (if (< written 1000) (number-to-string written) (format "%.1fk" (/ written 1000.0))))))))

(defun horizon-author-by (request)
  "Who does REQUEST, in words: the model's label, or this machine."
  (if (plist-get request :local) "this machine" (horizon-model-label (plist-get request :model))))

(defun horizon-author-work-began (what)
  "Note that WHAT begins, work of this machine that takes a while; return it.
It stands with the requests to the model, marked :local, so that whatever
shows what is being made shows it too; it is no request and costs nothing."
  (let ((work (list :what what :state 'flying :started (float-time) :local t
                    :model nil :sent 0 :written 0 :first nil :seconds nil :why nil)))
    (push work horizon-author--requests)
    (run-hook-with-args 'horizon-author-request-functions work)
    work))

(defun horizon-author-work-ended (work ok &optional why)
  "Note that WORK, begun by `horizon-author-work-began', ended, OK or not; WHY not."
  (plist-put work :state (if ok 'done 'failed))
  (plist-put work :seconds (- (float-time) (plist-get work :started)))
  (plist-put work :why (and (not ok) (or why "it did not work")))
  (run-hook-with-args 'horizon-author-request-functions work))

(defun horizon-author--familiar (prompt system callback)
  "Send PROMPT with SYSTEM by familiar's agent backend; CALLBACK gets the answer."
  (unless (or (fboundp 'familiar-request) (require 'familiar nil t))
    (user-error "Horizon composes with familiar, which is not there"))
  (unless (fboundp 'familiar-agent-available-p) (require 'familiar-agent nil t))
  (unless (and (fboundp 'familiar-agent-available-p) (familiar-agent-available-p))
    (user-error "The agent backend of familiar is not available; nothing was sent"))
  (let ((request (horizon-author--began prompt system)) pieces)
    (condition-case err
        ;; In pieces, so that one sees it being written while one waits.
        (familiar-request prompt :task 'horizon :via 'agent :system system :silent t :stream t
                          :model (horizon-model-id) :effort horizon-effort
                          :callback (lambda (response info)
                                      (cond ((and (stringp response) (not (plist-member info :tokens)))
                                             (push response pieces)
                                             (unless (plist-get request :first) (plist-put request :first (float-time)))
                                             (plist-put request :written (+ (plist-get request :written) (length response))))
                                            ;; The end; or all of it at once, from a backend that does not write in pieces.
                                            ((or (eq response t) (stringp response))
                                             (when (stringp response) (push response pieces))
                                             (horizon-author--ended request t info)
                                             (funcall callback (apply #'concat (nreverse pieces)) nil))
                                            ((null response)
                                             (horizon-author--ended request nil info)
                                             (funcall callback nil (format "%s" (or (plist-get info :status)
                                                                                    "no answer")))))))
      ;; Not sent at all: it is no request that waits.
      (error (horizon-author--ended request nil (list :status (error-message-string err)))
             (signal (car err) (cdr err))))))

(defun horizon-author--json (text)
  "The JSON object in TEXT as an alist, or nil.  Words around it are left out."
  (when (stringp text)
    (let* ((start (string-search "{" text))
           (end (and start (cl-position ?} text :from-end t))))
      (and start end (< start end)
           (ignore-errors
             (json-parse-string (substring text start (1+ end))
                                :object-type 'alist :array-type 'list
                                :null-object nil :false-object :false))))))

(defvar horizon-author-directives nil
  "What a prompt said about how it is to be answered: a plist, or nil.
:model and :effort stand in for `horizon-model' and `horizon-effort'.  It
holds for the requests sent while it is set, and for those their answers
set off: an answer is handed on with it in force again.")

(defun horizon-author-send (prompt system callback)
  "Send PROMPT with SYSTEM by `horizon-author-function'; CALLBACK as there.
Every request of Horizon goes this way; what the learner said about
themselves and what was noted about them goes with it, what the answer
notes about them is taken off it, and `horizon-author-directives' are
obeyed."
  (let* ((said horizon-author-directives)
         (for (horizon-author--where))
         (horizon-author-course (car for))
         (horizon-author-lesson-id (cdr for))
         (course horizon-author-course)
         (lesson horizon-author-lesson-id)
         (about (when-let* ((parts (delq nil (list (horizon-about-text) (horizon-notebook-text)))))
                  (string-join parts "\n\n")))
         (where (and course (plist-get (horizon-course course) :title)))
         (horizon-author--parts (horizon-author-footprint prompt system about))
         (horizon-author--texts (list :prompt prompt :instructions system :about about))
         (horizon-model (or (plist-get said :model) horizon-model))
         (horizon-effort (or (plist-get said :effort) horizon-effort)))
    (funcall horizon-author-function prompt
             (if about (concat system "\n\n" about) system)
             (lambda (&rest answer)
               (let ((horizon-author-directives said) (horizon-author-course course)
                     (horizon-author-lesson-id lesson))
                 (apply callback (horizon-notebook-take (car answer) where) (cdr answer)))))))

(defun horizon-author-ask (prompt system callback)
  "Send PROMPT with SYSTEM; CALLBACK gets the answer's JSON as an alist, or
nil and a word on why."
  (horizon-author-send prompt system
           (lambda (text why)
             (let ((json (horizon-author--json text)))
               (funcall callback json (cond (json nil) (why) (t "the answer was no JSON")))))))

(defun horizon-author--get (json key) (let ((value (cdr (assq key json)))) (if (eq value :false) nil value)))

(defconst horizon-author--json-only
  "Return ONLY one JSON object as described. No prose before or after it, no markdown fences, no commentary.")

;;;; Judging an answer in the learner's own words

(defvar horizon-ui-judge-function)
(declare-function horizon-ui-prop "horizon-ui")
(declare-function horizon-ui--to-json "horizon-ui")

(defconst horizon-author--judge-system
  (concat "You are the tutor in a lesson and read what a learner wrote in answer to an open question. Judge the understanding, not the wording: an answer in other words, shorter, or with small slips of language is right when it says what counts. What counts is given as points. Do not ask for more than the points. Answer in the language of the question. "
          "Return ONLY one JSON object, no prose around it, no markdown fences: {\"met\": [the numbers of the points the answer says, starting at 0], \"credit\": a number from 0 to 1, the share of what counts that the answer says, \"words\": \"two or three sentences to the learner, as `you`: what in their answer holds, and what is missing or wrong, named exactly; no praise for its own sake\"}.")
  "What the model is told when it judges an answer.")

(defun horizon-author-judge (node given callback)
  "Let the model judge GIVEN, the learner's answer to the exercise NODE.
CALLBACK gets the credit from 0 to 1, words for the learner and the
numbers of the points the answer says, or nil and a word on why nothing
came."
  (horizon-author-ask
   (format "Question:\n%s\n\nA model answer:\n%s\n\nWhat counts:\n%s\n\nThe learner's answer:\n%s"
           (horizon-ui-prop node :prompt "")
           (horizon-ui-prop node :answer "")
           (let ((n -1))
             (mapconcat (lambda (point) (format "%d. %s" (cl-incf n) point))
                        (horizon-ui-prop node :points) "\n"))
           given)
   horizon-author--judge-system
   (lambda (json why)
     (let ((credit (and json (horizon-author--get json 'credit))))
       (if (numberp credit)
           (funcall callback credit
                    (let ((words (horizon-author--get json 'words)))
                      (and (stringp words) words))
                    ;; Which points it found: the exercise ticks them.
                    (let ((met (horizon-author--get json 'met)))
                      (and (listp met) (cl-remove-if-not #'integerp met))))
         (funcall callback nil (or why "the answer could not be read")))))))

(setq horizon-ui-judge-function #'horizon-author-judge)

;;;; Intake

(defconst horizon-author--intake-system
  (concat
   "You prepare a course for one learner in Horizon, a learning environment. Someone told you what they want to learn. Decide what you must find out before a course can fit them exactly: not too easy, not too hard, about what they are after.

Two kinds of questions:
- \"ask\": what only the learner can tell and what would change the course: what they want to be able to do with it, which part of a wide topic, from which field they come. At most three. Before you write one, name to yourself the two different courses you would make from two different answers; if they are the same course, drop the question. Never ask about learning style, pace, time available, motivation or anything personal. Do not ask what the request already says.
- \"probe\": real questions on the topic that test what the learner knows, from easy to hard, three to five of them, each with one right option and two or three wrong ones that someone with a typical gap would choose. They place the learner; a self-rating would not. Each probe names the `level` it stands for (1 the basics, 5 advanced) and the `concept` it tests. An \"I don't know\" option is added for you, do not write one.

If the request is narrow and clear, ask less. If it is one word, ask more. If material comes with the request, ask which part of it they need, and probe what of it they know already.

JSON: {\"topic\": \"the topic in a few words\", \"questions\": [{\"id\": \"short-name\", \"kind\": \"ask\", \"question\": \"…\", \"why\": \"what the answer changes, said to the learner\", \"options\": [\"…\", \"…\"], \"many\": false}, {\"id\": \"…\", \"kind\": \"probe\", \"level\": 2, \"concept\": \"kebab-name\", \"question\": \"…\", \"options\": [{\"text\": \"…\", \"right\": true}, {\"text\": \"…\"}]}]}
An ask has two to five options; the learner can also write an answer of their own. Set `many` to true where several options can hold together.

"
   horizon-author--json-only))

(defcustom horizon-author-material-limit 400000
  "How many characters of a course's material the model is given at most.
For the questions before a course and for its plan: there all of it is
read, so that nothing in it is passed over."
  :type 'integer :group 'horizon)

(defcustom horizon-author-lesson-material-limit 60000
  "How many characters of a course's material one lesson is given at most.
Of longer material a lesson gets the passages that speak of what it
teaches, see `horizon-author-material-for'."
  :type 'integer :group 'horizon)

(defun horizon-author--words (text)
  "The words of TEXT that say what it is about, lower case, each once."
  (delete-dups
   (seq-filter (lambda (word) (> (length word) 3))
               (split-string (downcase text) "[^[:alnum:]]+" t))))

(defun horizon-author-material-for (about material limit)
  "The passages of MATERIAL that speak of ABOUT, at most LIMIT characters.
Material that fits is returned whole.  Else it is cut into passages at
empty lines, each counted by how many words of ABOUT are in it and how
often; the best are taken until LIMIT is reached and put in the order they
have in MATERIAL, with a mark where something was left out.  The beginning
is always there: it says what the whole is."
  (if (<= (length material) limit) material
    (let* ((words (horizon-author--words about))
           (passages nil) (start 0) (n 0) (size 2500))
      ;; Passages of about SIZE characters, ending at an empty line where there is one.
      (while (< start (length material))
        (let* ((end (min (length material) (+ start size)))
               ;; The last empty line in its second half, else where the size is reached.
               (cut (or (and (< end (length material))
                             (let ((at (+ start (/ size 2))) found)
                               (while (and (string-match "\n[ \t]*\n" material at) (<= (match-end 0) end))
                                 (setq found (match-end 0) at (match-end 0)))
                               found))
                        end))
               (text (substring material start cut))
               (low (downcase text))
               (score (if (zerop n) most-positive-fixnum
                        (cl-loop for word in words
                                 sum (let ((count 0) (at 0))
                                       (while (and (< count 5) (setq at (string-search word low at)))
                                         (setq count (1+ count) at (1+ at)))
                                       count)))))
          (push (list n score text) passages)
          (setq start cut n (1+ n))))
      ;; The beginning is there in any case, if need be not all of it.
      (let ((first (car (last passages))))
        (when (> (length (nth 2 first)) (/ limit 2))
          (setf (nth 2 first) (substring (nth 2 first) 0 (/ limit 2)))))
      (let ((left limit) taken)
        (dolist (passage (sort passages (lambda (a b) (or (> (nth 1 a) (nth 1 b))
                                                           (and (= (nth 1 a) (nth 1 b)) (< (car a) (car b)))))))
          (when (and (> (nth 1 passage) 0) (<= (length (nth 2 passage)) left))
            (push passage taken)
            (setq left (- left (length (nth 2 passage))))))
        (let ((last -1) (out nil))
          (dolist (passage (sort taken (lambda (a b) (< (car a) (car b)))))
            (unless (= (car passage) (1+ last)) (push "\n[… left out here …]\n" out))
            (push (nth 2 passage) out)
            (setq last (car passage)))
          (unless (= last (1- n)) (push "\n[… left out here …]\n" out))
          (apply #'concat (nreverse out)))))))

(defun horizon-author--material (material &optional about)
  "MATERIAL as a part of a prompt, or nil without any.
With ABOUT, what a lesson teaches in words, it is for that lesson: of long
material only the passages that speak of it."
  (when (and material (not (string-blank-p material)))
    (setq material
          (if about (horizon-author-material-for about material horizon-author-lesson-material-limit)
            (if (> (length material) horizon-author-material-limit)
                (concat (substring material 0 horizon-author-material-limit) "\n[cut off here]")
              material)))
    (concat "\n\n# Material the course is built on\nThe learner handed this over with the request; it matters more than anything you know about the topic yourself. Read all of it, from its beginning to its end, before you write anything. Teach what is in it, with its own names, keys and numbers, and do not put other facts in their place. Whatever you ask the learner, questions and exercises alike, ask it about what is in here. Where it says \"left out here\" or \"cut off here\", a passage is missing that you were not given.\n\n"
            ;; Marked, so that what a request is made of can be told.
            (propertize material 'horizon-part 'material)
            "\n")))

(defun horizon-author-intake (request known callback &optional material)
  "Ask what must be known before a course on REQUEST can be made.
KNOWN is what the learner said about themselves before, as text.  CALLBACK
gets a plist :topic :questions, each question a plist, or nil and why.
MATERIAL is a text the course is to be built on, or nil."
  (horizon-author-ask
   (concat "The learner wants to learn: " request
           (horizon-author--material material)
           (when (and known (not (string-blank-p known)))
             (concat "\n\nWhat they told you before, do not ask it again:\n" known)))
   horizon-author--intake-system
   (lambda (json why)
     (if (null json) (funcall callback nil why)
       (funcall
        callback
        (list :topic (or (horizon-author--get json 'topic) request)
              :questions
              (delq nil
                    (mapcar
                     (lambda (question)
                       (let ((kind (horizon-author--get question 'kind))
                             (options (horizon-author--get question 'options)))
                         (when (and (horizon-author--get question 'question) (consp options))
                           (list :id (format "%s" (or (horizon-author--get question 'id) (gensym "q")))
                                 :kind (if (equal kind "probe") 'probe 'ask)
                                 :question (horizon-author--get question 'question)
                                 :why (horizon-author--get question 'why)
                                 :level (horizon-author--get question 'level)
                                 :concept (horizon-author--get question 'concept)
                                 :many (horizon-author--get question 'many)
                                 :options (mapcar (lambda (option)
                                                    (if (stringp option) (list :text option)
                                                      (list :text (format "%s" (horizon-author--get option 'text))
                                                            :right (and (horizon-author--get option 'right) t))))
                                                  options)))))
                     (horizon-author--get json 'questions))))
        nil)))))

(defun horizon-author-answers-text (questions answers)
  "What the learner answered, as text for the model.
QUESTIONS are those of the intake; ANSWERS is an alist of a question's id
to what was answered: for an ask the words, for a probe the number of the
option chosen, or nil for \"I don't know\"."
  (mapconcat
   (lambda (question)
     (let ((answer (cdr (assoc (plist-get question :id) answers))))
       (if (eq (plist-get question :kind) 'probe)
           (let ((option (and (integerp answer) (nth answer (plist-get question :options)))))
             (format "- Probe (level %s, %s): %s → %s"
                     (or (plist-get question :level) "?") (or (plist-get question :concept) "?")
                     (plist-get question :question)
                     (cond ((null option) "did not know")
                           ((plist-get option :right) "answered right")
                           (t (format "answered wrong (chose: %s)" (plist-get option :text))))))
         (format "- %s → %s" (plist-get question :question)
                 (cond ((null answer) "no answer")
                       ((listp answer) (string-join answer "; "))
                       (t answer))))))
   questions "\n"))

;;;; Outline

(defconst horizon-author--outline-system
  (concat
   "You plan a course for one learner in Horizon, a learning environment. You get what they want to learn, what they answered about themselves, and how they did on probes that tested what they know.

Plan units and lessons:
- Start where the probes show the learner stands. Do not teach what they answered right, at most recall it in passing. What they answered wrong or did not know is where the course begins. With no probes, start from the basics the request implies.
- A lesson takes about five minutes and has one objective: something the learner can do afterwards, starting with a verb such as Derive, Distinguish, Predict, Convert, Debug, Choose, Trace, Build, Explain why. Never \"understand\", \"learn about\", \"explore\", \"know\".
- Each lesson names one to three concepts it teaches or practises, as ids in small letters with dashes. Use the same id whenever the same concept returns; from the second unit on, every unit takes up at least one concept of an earlier unit. There are fewer concepts than lessons times two.
- Each lesson has an `idea`: one sentence on how it could go, as a teacher who knows the subject would plan it for this very content: what the learner does, not what they read. Make the ideas differ from each other in kind, as the content differs: a prediction that is then tested, a fault to find, a slider that shows a law, a worked example that fades, a case to judge, a comparison, a thing to build up step by step.
- Order by what depends on what.

JSON: {\"title\": \"…\", \"summary\": \"one or two sentences, said to the learner\", \"concepts\": [{\"id\": \"kebab-name\", \"name\": \"…\", \"summary\": \"one sentence\", \"needs\": [\"ids of concepts it builds on\"]}], \"units\": [{\"title\": \"…\", \"summary\": \"one sentence\", \"lessons\": [{\"title\": \"…\", \"objective\": \"…\", \"concepts\": [\"kebab-name\"], \"idea\": \"…\"}]}]}

"
   horizon-author--json-only))

(defun horizon-author--outline-problems (course units lessons)
  "What is wrong with the outline COURSE, which should have UNITS and LESSONS."
  (let ((all (horizon-course-lessons course)) problems)
    (when (null all) (push "There are no lessons." problems))
    (when (> (length all) (* 2 lessons))
      (push (format "There are %d lessons; about %d were asked for." (length all) lessons) problems))
    (when (> (length (plist-get course :units)) (* 2 units))
      (push (format "There are %d units; about %d were asked for." (length (plist-get course :units)) units)
            problems))
    (dolist (lesson all)
      (let ((objective (or (plist-get lesson :objective) "")))
        (when (string-blank-p objective)
          (push (format "Lesson \"%s\" has no objective." (plist-get lesson :title)) problems))
        (when (string-match-p "\\`\\(understand\\|learn\\|explore\\|know\\|get to know\\|be familiar\\)\\b"
                              (downcase objective))
          (push (format "The objective of \"%s\" does not say what the learner can do: %s"
                        (plist-get lesson :title) objective)
                problems))
        (unless (plist-get lesson :concepts)
          (push (format "Lesson \"%s\" names no concept." (plist-get lesson :title)) problems))))
    (nreverse problems)))

(defun horizon-author--outline-course (json request)
  "The course JSON describes, its lessons without steps yet."
  (let ((n 0))
    (list :title (or (horizon-author--get json 'title) request)
          :topic request
          :summary (horizon-author--get json 'summary)
          :created (format-time-string "%F")
          :concepts (mapcar (lambda (concept)
                              (list :id (horizon-slug (horizon-author--get concept 'id))
                                    :name (or (horizon-author--get concept 'name)
                                              (horizon-author--get concept 'id))
                                    :summary (horizon-author--get concept 'summary)
                                    :needs (mapcar #'horizon-slug (horizon-author--get concept 'needs))))
                            (horizon-author--get json 'concepts))
          :units (mapcar
                  (lambda (unit)
                    (list :title (or (horizon-author--get unit 'title) "Unit")
                          :summary (horizon-author--get unit 'summary)
                          :lessons (mapcar
                                    (lambda (lesson)
                                      (list :id (format "l%d-%s" (cl-incf n)
                                                        (truncate-string-to-width
                                                         (horizon-slug (horizon-author--get lesson 'title)) 30))
                                            :title (or (horizon-author--get lesson 'title) (format "Lesson %d" n))
                                            :objective (horizon-author--get lesson 'objective)
                                            :concepts (mapcar #'horizon-slug (horizon-author--get lesson 'concepts))
                                            :idea (horizon-author--get lesson 'idea)))
                                    (horizon-author--get unit 'lessons))))
                  (horizon-author--get json 'units)))))

(defun horizon-author-outline (request answers scope wishes callback &optional material)
  "Plan a course on REQUEST for a learner who gave ANSWERS (text).
SCOPE is a name in `horizon-scopes'; WISHES is what the learner wants of
the lessons, in their words, or nil.  CALLBACK gets the course, written to
its file, or nil and why.  MATERIAL is a text the course is to be built
on, or nil; it is kept in the course for the lessons to come."
  (pcase-let* ((`(,_ ,units ,lessons ,aim) (or (assq scope horizon-scopes) (car horizon-scopes)))
               (prompt (format "The learner wants to learn: %s\n\nSize: about %d units and %d lessons in all, for %s.\n\n%s%s"
                               request units lessons aim
                               (if (and answers (not (string-blank-p answers)))
                                   (concat "What they answered:\n" answers "\n")
                                 "They were asked nothing.\n")
                               (concat
                                (if (and wishes (not (string-blank-p wishes)))
                                    (concat "\nHow they want the lessons to be, in their words: " wishes "\n")
                                  "")
                                (or (horizon-author--material material) ""))))
               (started (float-time)))
    (cl-labels
        ((accept (json why repaired)
           (if (null json) (funcall callback nil why)
             (let* ((course (horizon-author--outline-course json request))
                    (problems (horizon-author--outline-problems course units lessons)))
               (if (and problems (not repaired))
                   (horizon-author-ask
                    (concat prompt "\n\nYour plan was:\n" (json-encode json)
                            "\n\nIt has these problems; send the whole plan again without them:\n- "
                            (string-join problems "\n- "))
                    horizon-author--outline-system
                    (lambda (again why-again)
                      (if again (accept again why-again t) (finish course problems t))))
                 (finish course problems repaired)))))
         (finish (course problems repaired)
           (setq course (plist-put course :id (horizon-course-fresh-id (plist-get course :title))))
           (when (and wishes (not (string-blank-p wishes))) (setq course (plist-put course :wishes wishes)))
           (when (and answers (not (string-blank-p answers))) (setq course (plist-put course :profile answers)))
           (when (and material (not (string-blank-p material))) (setq course (plist-put course :material material)))
           (horizon-course-write course)
           (horizon-log :what 'composed :kind 'outline :course (plist-get course :id)
                        :lessons (length (horizon-course-lessons course))
                        :problems (length problems) :repaired repaired
                        :seconds (round (- (float-time) started)))
           (funcall callback (horizon-course (plist-get course :id)) nil)))
      (horizon-author-ask prompt horizon-author--outline-system
                          (lambda (json why) (accept json why nil))))))

;;;; A plan changed in the learner's words

(defconst horizon-author--change-system
  (concat
   "You change the plan of a course for one learner in Horizon, a learning environment. You get the plan as it is, what the learner said about themselves, and what they want changed, in their words.

Send the whole plan again: changed as they ask, and otherwise as it was.
- A lesson you keep keeps its `id`. Where `composed` is true the lesson is written already and the learner may have worked through it. Leave its objective and its concepts as they are and it stays as it is. Change its objective or its concepts and it is composed anew and what the learner did in it no longer counts: do that only where the wish asks for it.
- A new lesson has no `id`. It takes about five minutes and has one objective: something the learner can do afterwards, starting with a verb such as Derive, Distinguish, Predict, Convert, Debug, Choose, Trace, Build, Explain why; never \"understand\", \"learn about\", \"explore\", \"know\". It names one to three concepts, as ids in small letters with dashes, and has an `idea`: one sentence on how it could go, what the learner does in it.
- Leave a lesson out only where the wish asks for less, or where the lesson no longer belongs to what is asked.
- A concept that stays keeps its id. Add the concepts new lessons bring, with what they need.
- Order by what depends on what; units may be added, merged, renamed or reordered where the wish asks for it.
- `changed` says to the learner in one or two sentences what you changed. If the wish cannot be met by changing the plan (it is about how lessons look or are written, say), send the plan exactly as it was, every lesson with its `id`, and say that there.

JSON: {\"changed\": \"…\", \"title\": \"…\", \"summary\": \"one or two sentences, said to the learner\", \"concepts\": [{\"id\": \"kebab-name\", \"name\": \"…\", \"summary\": \"one sentence\", \"needs\": [\"ids of concepts it builds on\"]}], \"units\": [{\"title\": \"…\", \"summary\": \"one sentence\", \"lessons\": [{\"id\": \"the id of a lesson that is kept\", \"title\": \"…\", \"objective\": \"…\", \"concepts\": [\"kebab-name\"], \"idea\": \"…\"}]}]}

"
   horizon-author--json-only)
  "What the model is told when it changes the plan of a course.")

(defun horizon-author--plan-json (course)
  "The plan of COURSE as the model gets it when it is to change it."
  `((title . ,(or (plist-get course :title) ""))
    (summary . ,(or (plist-get course :summary) ""))
    (concepts . ,(vconcat (mapcar (lambda (concept)
                                    `((id . ,(plist-get concept :id))
                                      (name . ,(or (plist-get concept :name) ""))
                                      (summary . ,(or (plist-get concept :summary) ""))
                                      (needs . ,(vconcat (plist-get concept :needs)))))
                                  (plist-get course :concepts))))
    (units . ,(vconcat
               (mapcar (lambda (unit)
                         `((title . ,(or (plist-get unit :title) ""))
                           (summary . ,(or (plist-get unit :summary) ""))
                           (lessons . ,(vconcat
                                        (mapcar (lambda (lesson)
                                                  `((id . ,(plist-get lesson :id))
                                                    (title . ,(or (plist-get lesson :title) ""))
                                                    (objective . ,(or (plist-get lesson :objective) ""))
                                                    (concepts . ,(vconcat (plist-get lesson :concepts)))
                                                    (idea . ,(or (plist-get lesson :idea) ""))
                                                    (composed . ,(if (horizon-lesson-ready-p lesson) t :json-false))))
                                                (plist-get unit :lessons))))))
                       (plist-get course :units))))))

(defun horizon-author--changed-course (course json)
  "COURSE with the plan JSON brings, and what became of its lessons.
A cons of the course and a plist: :added, :removed and :anew, each the
titles of lessons, and :said, the model's words on what it changed.  A
lesson that is kept by its id keeps what was composed for it, unless its
objective or its concepts are others now: then it is composed anew."
  (let* ((old (horizon-course-lessons course))
         (ids (mapcar (lambda (lesson) (plist-get lesson :id)) old))
         (n (length old))
         (plain (lambda (text) (downcase (horizon--one-line (or text "")))))
         kept added anew)
    (cl-flet ((fresh (title)
                (let (id)
                  (while (progn (setq id (format "l%d-%s" (cl-incf n)
                                                 (truncate-string-to-width (horizon-slug title) 30)))
                                (member id ids)))
                  (push id ids)
                  id)))
      (let* ((units
              (mapcar
               (lambda (unit)
                 (list :title (or (horizon-author--get unit 'title) "Unit")
                       :summary (horizon-author--get unit 'summary)
                       :lessons
                       (mapcar
                        (lambda (lesson)
                          (let* ((id (horizon-author--get lesson 'id))
                                 (was (and (stringp id) (not (member id kept))
                                           (cl-find id old :key (lambda (l) (plist-get l :id)) :test #'equal)))
                                 (title (or (horizon-author--get lesson 'title) (plist-get was :title)
                                            (format "Lesson %d" (1+ n))))
                                 (objective (or (horizon-author--get lesson 'objective) (plist-get was :objective)))
                                 (concepts (or (mapcar #'horizon-slug (horizon-author--get lesson 'concepts))
                                               (plist-get was :concepts)))
                                 (idea (or (horizon-author--get lesson 'idea) (plist-get was :idea))))
                            (cond
                             ((null was)
                              (push title added)
                              (list :id (fresh title) :title title :objective objective
                                    :concepts concepts :idea idea))
                             (t
                              (push id kept)
                              (let ((now (copy-sequence was)))
                                (setq now (plist-put now :title title))
                                (setq now (plist-put now :objective objective))
                                (setq now (plist-put now :concepts concepts))
                                (setq now (plist-put now :idea idea))
                                (when (and (horizon-lesson-ready-p was)
                                           (not (and (equal (funcall plain objective)
                                                            (funcall plain (plist-get was :objective)))
                                                     (equal (sort (copy-sequence concepts) #'string<)
                                                            (sort (copy-sequence (plist-get was :concepts))
                                                                  #'string<)))))
                                  (push title anew)
                                  (dolist (key '(:steps :scheme :lisp)) (setq now (plist-put now key nil))))
                                now)))))
                        (horizon-author--get unit 'lessons))))
               (horizon-author--get json 'units)))
             (concepts (mapcar (lambda (concept)
                                 (list :id (horizon-slug (horizon-author--get concept 'id))
                                       :name (or (horizon-author--get concept 'name)
                                                 (horizon-author--get concept 'id))
                                       :summary (horizon-author--get concept 'summary)
                                       :needs (mapcar #'horizon-slug (horizon-author--get concept 'needs))))
                               (horizon-author--get json 'concepts)))
             (now (copy-sequence course)))
        (setq now (plist-put now :title (or (horizon-author--get json 'title) (plist-get course :title))))
        (setq now (plist-put now :summary (or (horizon-author--get json 'summary) (plist-get course :summary))))
        (when concepts (setq now (plist-put now :concepts concepts)))
        (setq now (plist-put now :units units))
        (cons now
              (list :added (nreverse added) :anew (nreverse anew)
                    :removed (cl-loop for lesson in old
                                      unless (member (plist-get lesson :id) kept)
                                      collect (plist-get lesson :title))
                    :said (let ((said (horizon-author--get json 'changed)))
                            (and (stringp said) (not (string-blank-p said)) said))))))))

(defun horizon-author-course-change (course wish callback)
  "Have the plan of COURSE changed as WISH says, in the learner's words.
CALLBACK gets a cons of the course as it would be and what became of its
lessons (see `horizon-author--changed-course'), or nil and why.  Nothing
is written here: who asked decides what is done with it."
  (let* ((horizon-author-course (plist-get course :id))
         (all (horizon-course-lessons course))
         (units (max 1 (length (plist-get course :units))))
         (prompt (concat
                  (format "What the learner asked for when the course was planned: %s\n"
                          (or (plist-get course :topic) ""))
                  (when-let* ((profile (plist-get course :profile))) (format "\nAbout the learner:\n%s\n" profile))
                  (when-let* ((wishes (plist-get course :wishes)))
                    (format "\nHow they want the lessons to be, in their words: %s\n" wishes))
                  "\nThe plan as it is:\n" (json-encode (horizon-author--plan-json course))
                  "\n\nWhat the learner wants changed, in their words: " wish "\n")))
    (cl-labels
        ((accept (json why repaired)
           (cond
            ((null json) (funcall callback nil why))
            ((null (horizon-author--get json 'units)) (funcall callback nil "the plan that came has no units"))
            (t
             (let* ((made (horizon-author--changed-course course json))
                    ;; A wish may ask for much more; twice as much is taken as meant.
                    (problems (horizon-author--outline-problems (car made) (* 2 units) (* 2 (max 1 (length all))))))
               (if (and problems (not repaired))
                   (horizon-author-ask
                    (concat prompt "\n\nYour plan was:\n" (json-encode json)
                            "\n\nIt has these problems; send the whole plan again without them:\n- "
                            (string-join problems "\n- "))
                    horizon-author--change-system
                    (lambda (again why-again)
                      (if again (accept again why-again t) (funcall callback made nil))))
                 (funcall callback made nil)))))))
      (horizon-author-ask prompt horizon-author--change-system
                          (lambda (json why) (accept json why nil))))))

;;;; The introduction of a course

(defconst horizon-author--expressions
  "A property marked \"may be an expression\" can follow what other parts hold: write {\"expr\": [WORD, ARGUMENT, …]} in its place. Arguments are numbers, strings or expressions again.
- [\"state\", \"ID\"]: what the part with that id holds now (a slider its number, a choice the number of its option from 0, a graph the id of its chosen node; an exercise \"ID/checked\" is true once it was checked, \"ID/credit\" its credit from 0 to 1).
- Numbers: + - * / mod pow min max abs sqrt exp ln log10 sin cos tan floor ceil round, clamp (as [\"clamp\", NUMBER, LOW, HIGH]), pi and e (as [\"pi\"] and [\"e\"]; a bare \"pi\" is a text).
- Comparing and deciding: = != < <= > >= between (as [\"between\", NUMBER, LOW, HIGH]) and or not if (as [\"if\", TEST, THEN, ELSE]), pick (as [\"pick\", KEY, K1, V1, K2, V2, …, ELSE]: the V whose K equals KEY, else ELSE).
- Text: concat, fixed (as [\"fixed\", NUMBER, DIGITS]), str, lower, upper, trim, join (as [\"join\", LIST, SEPARATOR]), number (a text read as a number).
- Lists: list, range (as [\"range\", FROM, TO, STEP]), map and filter (as [\"map\", \"x\", LIST, EXPRESSION] with [\"var\", \"x\"] inside; filter keeps the items for which EXPRESSION is true), sum, mean, count (how many items of a list are true), nth (as [\"nth\", INDEX, LIST], counted from 0), first, last, length, sort, reverse, contains (as [\"contains\", LIST-OR-TEXT, ITEM]). An array that starts with a string is always read as a word with its arguments: write a list of numbers plainly, [1, 2, 3], but a list of strings as [\"list\", \"a\", \"b\"].
In a plot, a curve's y is such an expression in [\"var\", \"x\"].
Every part also takes `when`: with an expression there, the part is shown only while it is true. That is how something appears after a prediction ({\"expr\": [\"state\", \"q1/checked\"]}), or how a text reacts to a slider.")

(defun horizon-author--introduction-system (&optional kind)
  "What the model is told to write an introduction of KIND, a name."
  (let ((kind (or (horizon-introduction-kind kind) (horizon-introduction-kind 'standard))))
   (concat
   "You write the introduction of a course for one learner in Horizon, a learning environment inside Emacs. It is the first thing they see once the course is planned, before any lesson and before anything is asked of them. It is one screen they read from top to bottom: a tree of parts from the catalog below, with a stack as its root. Horizon shows the title and the summary of the course above what you write: do not repeat them, and put no heading before your opening. Right below what you write Horizon shows the plan of the course, its units and lessons: do not list the lessons.

There are many ways to begin a course. For this one the learner chose: "
   (plist-get kind :label) " (" (plist-get kind :what) ")

"
   (plist-get kind :brief)
   "

Whatever the way of beginning:
- It is written for this learner and this course: take up what they said about themselves and what they want it for. What they know already is not taught again.
- No exercise, nothing that is checked: nothing is asked of them yet.
- A picture is one of the parts chart, drawing, flow, graph, heat, plot, scene and timeline; a table, a stat or steps are none. It is never decoration: it carries an idea better than words do, and one sentence says what to look at.
"
   (let ((range (or (plist-get kind :words) '(60 . 450))))
     (format "- Its length is checked: the words the learner reads in it, those of tables, terms and steps included, are at least %d and at most %d.\n"
             (car range) (cdr range)))
   "- Write plainly. No praise of the subject or the learner, no exclamation marks, no filler.
- Say nothing you are not sure of. What is invented for the sake of an example is recognisable as an example.

"
   horizon-author--expressions
   "\n\nJSON: {\"introduction\": {\"type\": \"stack\", \"children\": [ … ]}}\nA node is {\"type\": NAME, \"id\": optional, …its properties…, \"children\": [nodes] for parts that hold children}.\n\n"
   horizon-author--json-only
   "\n\n# The catalog of parts\n\n"
   (horizon-ui-catalog '(layout text input figure)))))

(defun horizon-author--introduction-prompt (course wish)
  "What the model is told about COURSE to introduce it; WISH is the learner's."
  (concat
   (format "Course: %s\n%s\nWhat the learner asked for: %s\n" (plist-get course :title)
           (or (plist-get course :summary) "") (or (plist-get course :topic) ""))
   (when-let* ((profile (plist-get course :profile))) (format "\nAbout the learner:\n%s\n" profile))
   (horizon-author--material (plist-get course :material))
   "\nThe plan of the course, which they see below your introduction:\n"
   (mapconcat
    (lambda (unit)
      (concat "- " (plist-get unit :title)
              (when-let* ((summary (plist-get unit :summary))) (concat ": " summary))
              "\n"
              (mapconcat (lambda (lesson)
                           (format "  - %s: %s" (plist-get lesson :title) (or (plist-get lesson :objective) "")))
                         (plist-get unit :lessons) "\n")))
    (plist-get course :units) "\n")
   "\n\nIts concepts:\n"
   (mapconcat (lambda (concept)
                (format "- %s: %s" (plist-get concept :name) (or (plist-get concept :summary) "")))
              (plist-get course :concepts) "\n")
   (when-let* ((wishes (or (plist-get course :wishes) (horizon-pref :wishes))))
     (format "\n\nHow the learner wants things to be, in their words (follow it): %s" wishes))
   (when (and wish (not (string-blank-p wish)))
     (format "\n\nFor this introduction the learner asked: %s" wish))))

(defun horizon-author-introduction (course callback &optional wish kind)
  "Write the introduction of COURSE, of the KIND named.
CALLBACK gets the course as it is then, with the introduction in its file,
or nil and why.  WISH is what the learner wants of it, or nil.  KIND is a
name from `horizon-introduction-kinds'; without one it is the kind the
course has, or the one new courses begin with.  Each kind is kept once:
the one written now is shown, the others stay in the course."
  (let* ((horizon-author-course (plist-get course :id))
         (kind (let ((name (or kind (plist-get course :introduction-kind))))
                 (if (and name (horizon-introduction-kind name)
                          (not (plist-get (horizon-introduction-kind name) :document)))
                     name
                   (horizon-introduction-default-kind))))
         (system (horizon-author--introduction-system kind))
         (prompt (horizon-author--introduction-prompt course wish))
         (started (float-time)))
    (cl-labels
        ((tree (json)
           (when-let* ((node (and json (horizon-author--get json 'introduction)))
                       ((assq 'type node)))
             (horizon-ui-from-json node)))
         (store (tree problems first-problems repaired)
           (let* ((file (horizon-course-file course))
                  ;; The file as it is now: lessons may have been made meanwhile.
                  (now (progn (remhash file horizon--course-cache)
                              (if (file-exists-p file) (horizon-course-read file) course))))
             (let ((checked (horizon-introduction-checked tree)))
               (setq now (plist-put now :introduction checked))
               (setq now (plist-put now :introduction-kind kind))
               (setq now (plist-put now :introductions
                                    (append (cl-remove kind (plist-get now :introductions)
                                                       :key (lambda (one) (plist-get one :kind)))
                                            (list (append (list :kind kind :tree checked)
                                                          (and wish (not (string-blank-p wish))
                                                               (list :wish wish))))))))
             (horizon-course-write now)
             (horizon-log :what 'composed :kind 'introduction :as kind :course (plist-get course :id)
                          :problems-first first-problems :problems (length problems)
                          :repaired repaired :seconds (round (- (float-time) started)))
             (let ((written (horizon-course (plist-get course :id))))
               (run-hook-with-args 'horizon-author-progress-functions written "The introduction is ready")
               (funcall callback written nil))))
         (accept (json why)
           (let ((made (tree json)))
             (if (null made) (funcall callback nil (or why "no introduction came back"))
               (let ((problems (horizon-introduction-problems made kind)))
                 (if (null problems) (store made nil 0 nil)
                   (horizon-author-ask
                    (concat prompt "\n\nYour introduction was:\n" (json-encode json)
                            "\n\nIt has these problems. Send the whole introduction again without them; keep what was good exactly as it was:\n- "
                            (string-join problems "\n- "))
                    system
                    (lambda (again _why)
                      (let* ((made-again (tree again))
                             (problems-again (and made-again (horizon-introduction-problems made-again kind))))
                        ;; The repair is kept only when it has fewer problems.
                        (cond ((and made-again (< (length problems-again) (length problems)))
                               (store made-again problems-again (length problems) t))
                              ((horizon-introduction-checked made)
                               (store made problems (length problems) nil))
                              (t (funcall callback nil "the introduction could not be drawn"))))))))))))
      (horizon-author-ask prompt system #'accept))))

;;;; The icon

(defconst horizon-author--icon-system
  (concat
   "You draw the icon of a course in Horizon, a learning environment inside Emacs. The learner knows the course again by it among their others: on its card, over its introduction. So it shows ONE thing that belongs to this topic and to no other (for sourdough a round loaf with its scored crust, not a book; for binary search a row of cells with the middle one marked, not a magnifier), reduced to what is still recognised when it is as small as a letter.

How it is drawn:
- A frame is the inside of an SVG picture 24 by 24 units large, made of path, circle, ellipse, rect, line, polyline, polygon and g elements. No <svg> around it, no text, no image, no style attribute, nothing from outside, at most 2400 characters.
- It is made of lines. Every element is already drawn with stroke-width 1.7, round ends and joins, no fill, in the colour of the text: write none of that. Give an element stroke=\"accent\" to draw it in the icon's own colour, fill=\"soft\" to fill it lightly with that colour, fill=\"accent\" for a small solid dot. That is all most icons need, and it fits a light and a dark theme.
- Only where the thing is known by its colours (a flag, a traffic light, a ripe tomato), name them as stroke or fill: red, orange, yellow, green, cyan, blue, violet, white, black, grey. They are taken from the learner's theme. An icon you call red in `text` is drawn with red, not with accent: accent may be any colour. No other colour names, no # values.
- Keep 2 units free at every edge. Use 3 to 7 elements; one to three of them carry the accent. Few bold shapes are known again more easily than many fine ones; what is smaller than 2 units is lost.
- Under the mouse it moves. Either give one frame and `move`: \"spin\" (it turns around its middle; only for what is round with spokes, teeth or rays), \"wiggle\" (it rocks left and right), \"pulse\" (it grows and shrinks a little), \"bounce\" (it hops) or \"none\". Or draw 2 to 4 frames that tell a tiny story when shown in a row, a tenth of a second each (a flame that flickers, a hand that goes on, a wave that passes): the same drawing with one part changed, not different drawings.
- `hue` is its own colour: a number from 0 to 5, one of the six colours of the learner's theme. Take one the learner's other courses do not have, if there are others.
- `text` says in a few words what it shows.

JSON: {\"icon\": {\"frames\": [\"one frame, or 2 to 4\"], \"move\": \"spin, wiggle, pulse, bounce or none; none with several frames\", \"hue\": a number from 0 to 5, \"text\": \"…\"}}

"
   horizon-author--json-only)
  "What the model is told when it draws the icon of a course.")

(defun horizon-author--icon-prompt (course wish others)
  "The request for the icon of COURSE, by WISH; OTHERS are the other courses."
  (concat
   (format "# The course\nTitle: %s\nTopic: %s\nIn short: %s\nIts concepts: %s\n"
           (plist-get course :title) (or (plist-get course :topic) "") (or (plist-get course :summary) "")
           (mapconcat (lambda (concept) (or (plist-get concept :name) (plist-get concept :id)))
                      (plist-get course :concepts) ", "))
   (when-let* ((icons (delq nil (mapcar (lambda (other)
                                          (when-let* ((icon (plist-get other :icon)))
                                            (format "- %s: %s, hue %s" (plist-get other :title)
                                                    (or (plist-get icon :text) (plist-get icon :name) "an icon")
                                                    (or (plist-get icon :hue) "unknown"))))
                                        others))))
     (concat "\n# The icons of the learner's other courses; yours must not be taken for one of them\n"
             (string-join icons "\n") "\n"))
   (when (and wish (not (string-blank-p wish)))
     (format "\n# What the learner wants of the icon\n%s\n" wish))))

(defun horizon-author-icon (course callback &optional wish)
  "Have the icon of COURSE drawn.
CALLBACK gets the course as it is then, with the icon in its file, or nil
and why.  WISH is what the learner wants of it, or nil."
  (let* ((id (plist-get course :id))
         (horizon-author-course id)
         (system horizon-author--icon-system)
         (prompt (horizon-author--icon-prompt
                  course wish
                  (cl-remove id (horizon-courses) :key (lambda (other) (plist-get other :id)) :test #'equal)))
         (started (float-time)))
    (cl-labels
        ((icon (json)
           (when-let* ((object (and json (horizon-author--get json 'icon)))
                       ((consp object)))
             ;; The library is for the learner to choose from; the model draws.
             (cl-loop for (key value) on (horizon-icon-from-json object) by #'cddr
                      unless (eq key :name) append (list key value))))
         (store (made first repaired)
           (let* ((file (horizon-course-file course))
                  ;; The file as it is now: lessons may have been made meanwhile.
                  (now (progn (remhash file horizon--course-cache)
                              (if (file-exists-p file) (horizon-course-read file) course))))
             (horizon-course-write (plist-put now :icon made))
             (horizon-log :what 'composed :kind 'icon :course id :problems-first first :repaired repaired
                          :frames (length (plist-get made :frames)) :seconds (round (- (float-time) started)))
             (funcall callback (horizon-course id) nil)))
         (accept (json why)
           (let* ((made (icon json)) (problems (and made (horizon-icon-problems made))))
             (cond ((null made) (funcall callback nil (or why "no icon came back")))
                   ((null problems) (store made 0 nil))
                   (t (horizon-author-ask
                       (concat prompt "\n\nYour icon was:\n" (json-encode json)
                               "\n\nIt has these problems. Send the whole icon again without them:\n- "
                               (string-join problems "\n- "))
                       system
                       (lambda (again why-again)
                         (let ((made-again (icon again)))
                           (if (and made-again (null (horizon-icon-problems made-again)))
                               (store made-again (length problems) t)
                             (funcall callback nil
                                      (or why-again (format "the icon could not be shown: %s" (car problems)))))))))))))
      (horizon-author-ask prompt system #'accept))))

;;;; Lessons

(defconst horizon-author--lisp
  "You may also use Emacs Lisp where it lets you make something the parts cannot: write {\"lisp\": \"FORM\"} in place of any value that may be an expression (FORM sees `state`, a function of an id that returns what that part holds), [\"lisp\", \"FORM\"] as an action, and a custom grader as the `done` of a goal. If the lesson needs a part that does not exist (a special board, a simulation, a small game of the subject), define it: put Emacs Lisp source into \"lisp\" at the top level of your answer, using (horizon-ui-define NAME \"DOC\" :group figure :props ((NAME TYPE \"DOC\") …) :draw (lambda (node context) …)) where the draw function returns a list of strings, one per line, (plist-get context :width) columns wide at most, reads properties with (horizon-ui-value node :NAME context), what parts hold with (horizon-ui-state context \"ID\"), and makes a piece clickable with (horizon-ui-live STRING node :sub \"NAME\" :act '(set \"ID\" VALUE) :title \"…\" :info \"…\" :does \"…\"). Name such parts with a prefix of the lesson. Use Lisp only where it earns its place; plain parts are checked more thoroughly.")

(defun horizon-author--lesson-system (lisp)
  (concat
   "You compose one lesson of a course for one learner in Horizon, a learning environment inside Emacs. A lesson is a list of steps. A step is one screen, a tree of parts from the catalog below, which the learner reads, works and answers; then they go on to the next step.

There is no template. Decide what shape teaches THIS objective best, as a teacher who knows the subject deeply would, and compose it from the parts. Two lessons should feel as different as their contents are. Some shapes, as a start for your own:
a prediction the learner commits to before they see what really happens; a worked example whose steps fade until the learner does them alone; something faulty to find and repair; a slider and a plot bound to it, and a goal to reach by moving it; a case to judge; two things to tell apart; a thing built up piece by piece; a puzzle first and its explanation after; a graph to explore before questions about it.

What makes a lesson teach, whatever its shape:
- Step 1 is the opening and holds no exercise. It says what this lesson is about and why it is worth having: where one meets it, what goes wrong without it, or what the learner can do at its end that they cannot do now. It shows that where it can be shown: a figure, a small real example, something that moves or reacts to a slider. Open in another way each time, as the content asks: a case, a picture, a question left open, a thing to try out. No list of contents, no \"In this lesson you will learn\". Sixty to a hundred words.
- From then on the learner does more than they read: more than half of the steps hold an exercise, the first exercise comes in step 2 or 3, and there are never two steps in a row with nothing to do.
- Every idea gets four things, in the order the shape you chose asks for: its name, one concrete instance, what it is NOT or what it is confused with, and a test.
- Never test what was not taught, except as an open prediction or a puzzle before its explanation, which is there to make the learner curious and which they need not get right; say so in its feedback.
- The answer to an exercise is not readable on the same screen above it.
- Every wrong option of a pick has a `why` that names the mistake behind choosing it, said to the learner. Options are alike in length and form. No \"all of the above\", no \"none of the above\", no joke options.
- Every exercise names its `concept` (one of the lesson's), has one or two `hints` in stages (the first only nudges) and an `explain` that says why the right answer is right.
- Texts are short: one idea per text part, at most about sixty words. Use a figure where a picture carries the idea better than words, a table for things side by side, code parts for code. Where the subject can be shown as a thing made of parts (a machine, a stack of layers, a path, a small landscape), show it as a `scene` whose parts the learner can touch, each with what it stands for, rather than as a plain diagram: an illustration makes curious, a diagram only sorts. The opening is the best place for one.
- Bind figures to inputs with expressions wherever something depends on something: that is what a screen can do and a page cannot.
- Use the `goal` exercise to make exercises of your own from any parts.
- Five to nine steps. The last step looks back: the learner recalls or applies the whole of it once more.
- Give ids to parts other parts refer to, short and unique within the step.
- Write to the learner directly and plainly. No praise, no exclamation marks, no filler.

"
   horizon-author--expressions
   (if lisp (concat "\n\n" horizon-author--lisp) "")
   "\n\nJSON: {\"scheme\": \"the shape you chose, in one sentence\", \"steps\": [{\"type\": \"stack\", \"children\": [ … ]}, … ]"
   (if lisp ", \"lisp\": \"optional Emacs Lisp source that defines parts\"" "")
   "}\nA node is {\"type\": NAME, \"id\": optional, …its properties…, \"children\": [nodes] for parts that hold children}.\n\n"
   horizon-author--json-only
   "\n\n# The catalog of parts\n\n"
   (horizon-ui-catalog)))

(defun horizon-author--liked ()
  "What the learner said about the shapes of lessons.
\(LIKED . DISLIKED), each a list of sentences."
  (let (liked disliked)
    (maphash (lambda (_key entry)
               (when-let* ((scheme (plist-get entry :scheme)))
                 (pcase (plist-get entry :liked)
                   (0 (push scheme liked))
                   (2 (push scheme disliked)))))
             (plist-get (horizon-state) :schemes))
    (cons (seq-take liked 6) (seq-take disliked 6))))

(defun horizon-author--lesson-prompt (course lesson)
  "What the model is told about LESSON of COURSE."
  (let* ((lessons (horizon-course-lessons course))
         (at (cl-position lesson lessons))
         (before (seq-take lessons at))
         (after (nthcdr (1+ at) lessons))
         (taught (delete-dups (cl-loop for l in before append (copy-sequence (plist-get l :concepts)))))
         (later (cl-set-difference
                 (delete-dups (cl-loop for l in after append (copy-sequence (plist-get l :concepts))))
                 (append taught (plist-get lesson :concepts)) :test #'equal))
         (schemes (delq nil (mapcar (lambda (l) (plist-get l :scheme)) (last before 4))))
         (taste (horizon-author--liked))
         (concept (lambda (id)
                    (let ((entry (cl-find id (plist-get course :concepts)
                                          :key (lambda (c) (plist-get c :id)) :test #'equal)))
                      (if entry (format "%s (%s): %s" id (plist-get entry :name) (or (plist-get entry :summary) ""))
                        id)))))
    (concat
     (format "Course: %s\n%s\nWhat the learner asked for: %s\n" (plist-get course :title)
             (or (plist-get course :summary) "") (or (plist-get course :topic) ""))
     (when-let* ((profile (plist-get course :profile))) (format "\nAbout the learner:\n%s\n" profile))
     (horizon-author--material
      (plist-get course :material)
      (concat (plist-get lesson :title) " " (plist-get lesson :objective) " " (plist-get lesson :idea) " "
              (mapconcat concept (plist-get lesson :concepts) " ")))
     (when-let* ((wishes (plist-get course :wishes)))
       (format "\nHow the learner wants lessons to be, in their words (follow it): %s\n" wishes))
     (when-let* ((always (horizon-pref :wishes)))
       (format "\nHow this learner wants every lesson to be, in their words (follow it): %s\n" always))
     (when-let* ((wishes (plist-get lesson :wishes)))
       (format "\nFor this lesson the learner asked: %s\n" wishes))
     (format "\nThe lesson to compose: %s\nObjective: %s\nIts concepts:\n%s\n"
             (plist-get lesson :title) (or (plist-get lesson :objective) "")
             (mapconcat (lambda (id) (concat "- " (funcall concept id))) (plist-get lesson :concepts) "\n"))
     (when-let* ((idea (plist-get lesson :idea)))
       (format "An idea of how it could go, from the plan (improve on it where you can): %s\n" idea))
     (when before
       (format "\nLessons before it: %s\nConcepts already taught (use them, test them in passing, do not teach them again): %s\n"
               (mapconcat (lambda (l) (plist-get l :title)) (last before 6) "; ")
               (if taught (string-join taught ", ") "none")))
     (when after
       (format "Lessons after it: %s\nConcepts kept for later (do not teach them here): %s\n"
               (mapconcat (lambda (l) (plist-get l :title)) (seq-take after 3) "; ")
               (if later (string-join later ", ") "none")))
     (when schemes
       (format "\nThe lessons before had these shapes; shape this one differently from all of them:\n- %s\n"
               (string-join schemes "\n- ")))
     (when (car taste)
       (format "\nShapes this learner said suit them (more in this spirit, not copies):\n- %s\n"
               (string-join (car taste) "\n- ")))
     (when (cdr taste)
       (format "\nShapes this learner said do not suit them (avoid):\n- %s\n"
               (string-join (cdr taste) "\n- "))))))

(defun horizon-author--lesson-from (json lesson)
  "LESSON with the steps, scheme and Lisp that JSON brings."
  (let ((lesson (copy-sequence lesson))
        (horizon-ui-allow-lisp horizon-author-lisp))
    (setq lesson (plist-put lesson :scheme (horizon-author--get json 'scheme)))
    (setq lesson (plist-put lesson :lisp (let ((lisp (horizon-author--get json 'lisp)))
                                           (and (stringp lisp) (not (string-blank-p lisp)) lisp))))
    (horizon-lesson-prepare lesson)
    (plist-put lesson :steps
               (delq nil (mapcar (lambda (step)
                                   (when (assq 'type step)
                                     (car (horizon-ui-check (horizon-ui-from-json step)))))
                                 (horizon-author--get json 'steps))))))

(defun horizon-author--raw-problems (json lesson)
  "What is wrong with the lesson in JSON, before anything is left out."
  (let* ((horizon-ui-allow-lisp horizon-author-lisp)
         (raw (copy-sequence lesson)))
    (setq raw (plist-put raw :lisp (horizon-author--get json 'lisp)))
    (setq raw (plist-put raw :steps (mapcar #'horizon-ui-from-json
                                            (cl-remove-if-not (lambda (step) (assq 'type step))
                                                              (horizon-author--get json 'steps)))))
    (append (unless (horizon-author--get json 'scheme) (list "There is no `scheme`."))
            (horizon-lesson-problems raw))))

(defun horizon-author-variety (course lesson)
  "How much the shape of LESSON differs from the lessons of COURSE before it.
The least distance to any of them, from 0 (a copy) to 1; nil for the first."
  (let* ((lessons (horizon-course-lessons course))
         (before (cl-remove-if-not #'horizon-lesson-ready-p
                                   (seq-take lessons (or (cl-position (plist-get lesson :id) lessons
                                                                      :key (lambda (l) (plist-get l :id))
                                                                      :test #'equal)
                                                         0))))
         (shape (horizon-lesson-shape lesson)))
    (and before
         (apply #'min (mapcar (lambda (other) (horizon-shape-distance shape (horizon-lesson-shape other)))
                              before)))))

(defun horizon-author--lesson-json (lesson)
  "LESSON as the model wrote it: what it gets back when it is to change it."
  `((scheme . ,(or (plist-get lesson :scheme) ""))
    (steps . ,(vconcat (mapcar #'horizon-ui--to-json (plist-get lesson :steps))))
    ,@(when-let* ((lisp (plist-get lesson :lisp))) `((lisp . ,lisp)))))

(defun horizon-author-lesson (course lesson callback &optional change)
  "Compose the steps of LESSON of COURSE.
CALLBACK gets the course as it is then, with the lesson written into its
file, or nil and why.  With CHANGE, words of the learner, the lesson is
not composed from nothing: the model gets it as it is and changes what
the words ask for.  Until that has come and holds, the lesson stays as
it is."
  (let* ((horizon-author-course (plist-get course :id))
         (horizon-author-lesson-id (plist-get lesson :id))
         (system (horizon-author--lesson-system horizon-author-lisp))
         (prompt (concat
                  (horizon-author--lesson-prompt course lesson)
                  (when change
                    (concat "\nThe lesson is composed already. As it is now:\n"
                            (json-encode (horizon-author--lesson-json lesson))
                            "\n\nThe learner wants it changed like this, in their words: " change
                            "\nSend the whole lesson again with that change. What the words do not touch stays exactly as it is: the steps, their order, the parts and their ids. The shape need not differ from the lessons before; it is this lesson's own.\n"))))
         (id (plist-get lesson :id))
         (started (float-time)))
    (cl-labels
        ((store (made problems first-problems repaired)
           (let* ((file (horizon-course-file course))
                  ;; The file as it is now: other lessons may have been made meanwhile.
                  (now (progn (remhash file horizon--course-cache)
                              (if (file-exists-p file) (horizon-course-read file) course)))
                  (target (horizon-course-lesson now id)))
             (cl-loop for (key value) on made by #'cddr
                      do (when (memq key '(:steps :scheme :lisp)) (plist-put target key value)))
             (unless (plist-member target :steps) (nconc target (list :steps (plist-get made :steps))))
             (horizon-course-write now)
             (let ((written (horizon-course (plist-get course :id))))
               (horizon-log :what 'composed :kind 'lesson :course (plist-get course :id) :lesson id
                            :lisp (and horizon-author-lisp t) :used-lisp (and (plist-get made :lisp) t)
                            :customized (and change t)
                            :steps (length (plist-get made :steps))
                            :problems-first first-problems :problems (length problems)
                            :repaired repaired
                            :variety (horizon-author-variety written (horizon-course-lesson written id))
                            :shape (horizon-lesson-shape made)
                            :seconds (round (- (float-time) started)))
               (run-hook-with-args 'horizon-author-progress-functions written
                                   (format "Lesson \"%s\" is ready" (plist-get lesson :title)))
               (funcall callback written nil))))
         (accept (json why)
           (if (null json) (funcall callback nil why)
             (let ((problems (horizon-author--raw-problems json lesson)))
               (if (null problems)
                   (store (horizon-author--lesson-from json lesson) nil 0 nil)
                 (horizon-author-ask
                  (concat prompt "\n\nYour lesson was:\n" (json-encode json)
                          "\n\nIt has these problems. Send the whole lesson again without them; keep what was good exactly as it was:\n- "
                          (string-join problems "\n- "))
                  system
                  (lambda (again _why)
                    (let ((problems-again (and again (horizon-author--raw-problems again lesson))))
                      ;; The repair is kept only when it has fewer problems.
                      (if (and again (< (length problems-again) (length problems)))
                          (store (horizon-author--lesson-from again lesson) problems-again (length problems) t)
                        (let ((made (horizon-author--lesson-from json lesson)))
                          (if (plist-get made :steps)
                              (store made problems (length problems) nil)
                            (funcall callback nil "the lesson could not be drawn"))))))))))))
      (horizon-author-ask prompt system #'accept))))

;;;; The whole course, ahead of the learner

(defcustom horizon-author-width 2
  "How many lessons of one course are composed at the same time.
More is sooner done: the model writes each as fast as it would alone (five
requests at once were measured, none slower for it).  A lesson is told the
shapes of those before it so that it gets another; those composed beside it
are not there yet to be told.  The settings have it too."
  :type 'natnum :group 'horizon)

(defvar horizon-author--writers (make-hash-table :test #'equal)
  "What is being composed: a course's id to a table.
In it `flying' are the ids of the lessons asked for, `tried' those asked for
a second time, `failed' an alist of id to why, `waiting' an alist of id to
functions to call, `all' whether every lesson is to be made, `done' what to
call then, and `seconds' how long the lessons made so far took.")

(defun horizon-author--writer (id &optional make)
  "The table of what is being composed for the course ID; MAKE it if missing."
  (or (gethash id horizon-author--writers)
      (and make (puthash id (make-hash-table :test #'eq) horizon-author--writers))))

(defun horizon-author-flying (course)
  "The ids of the lessons of COURSE that are being composed now."
  (when-let* ((writer (horizon-author--writer (plist-get course :id)))) (gethash 'flying writer)))

(defun horizon-author-outlook (course)
  "How far COURSE is composed, a plist.
:ready and :all count lessons, :flying those being made now (:making has
their ids, :each the seconds a lesson took on average so far), :whole says
that every lesson is being made, :failed lists (ID . WHY), and :seconds is
about how long the rest takes, where every lesson is being made."
  (let* ((writer (horizon-author--writer (plist-get course :id)))
         (lessons (horizon-course-lessons course))
         (ready (cl-count-if #'horizon-lesson-ready-p lessons))
         (took (and writer (gethash 'seconds writer)))
         (each (if took (/ (apply #'+ took) (float (length took))) 150.0)))
    (list :ready ready :all (length lessons)
          :flying (length (and writer (gethash 'flying writer)))
          :making (and writer (gethash 'flying writer))
          :each (and took each)
          :whole (and writer (gethash 'all writer) t)
          :failed (and writer (gethash 'failed writer))
          :seconds (and writer (gethash 'all writer)
                        (round (* each (ceiling (- (length lessons) ready) (float (max 1 horizon-author-width)))))))))

(defun horizon-author--fly (course lesson-id)
  "Have the lesson LESSON-ID of COURSE composed, and go on when it is there."
  (let* ((id (plist-get course :id)) (writer (horizon-author--writer id t)) (started (float-time)))
    (puthash 'flying (cons lesson-id (gethash 'flying writer)) writer)
    (horizon-author-lesson
     course (horizon-course-lesson course lesson-id)
     (lambda (now why)
       (puthash 'flying (remove lesson-id (gethash 'flying writer)) writer)
       (cond (now (puthash 'seconds (cons (- (float-time) started) (gethash 'seconds writer)) writer)
                  (horizon-author--landed writer lesson-id now nil))
             ;; Once more: an answer that could not be read is often chance.
             ((not (member lesson-id (gethash 'tried writer)))
              (puthash 'tried (cons lesson-id (gethash 'tried writer)) writer)
              (horizon-author--fly (or (horizon-course id) course) lesson-id))
             (t (puthash 'failed (cons (cons lesson-id why) (gethash 'failed writer)) writer)
                (horizon-author--landed writer lesson-id nil why)))
       (horizon-author--more id)))))

(defun horizon-author--landed (writer lesson-id now why)
  "Tell those of WRITER who wait for LESSON-ID: the course NOW, or nil and WHY."
  (let ((waiting (cdr (assoc lesson-id (gethash 'waiting writer)))))
    (puthash 'waiting (cl-remove lesson-id (gethash 'waiting writer) :key #'car :test #'equal) writer)
    (dolist (function (reverse waiting))
      (with-demoted-errors "Horizon: %S" (funcall function now why)))))

(defun horizon-author--more (id)
  "Have the next lessons of the course ID composed, or say that all is done."
  (when-let* ((writer (horizon-author--writer id)) (course (horizon-course id)))
    (when (gethash 'all writer)
      (let (next)
        (while (and (eq writer (horizon-author--writer id))
                    (< (length (gethash 'flying writer)) (max 1 horizon-author-width))
                    (setq next (cl-find-if
                                (lambda (lesson)
                                  (not (or (horizon-lesson-ready-p lesson)
                                           (member (plist-get lesson :id) (gethash 'flying writer))
                                           (assoc (plist-get lesson :id) (gethash 'failed writer)))))
                                (horizon-course-lessons (setq course (or (horizon-course id) course))))))
          (horizon-author--fly course (plist-get next :id)))))
    (when (and (eq writer (horizon-author--writer id)) (null (gethash 'flying writer)))
      (remhash id horizon-author--writers)
      (when (gethash 'all writer)
        (let* ((course (or (horizon-course id) course)) (failed (gethash 'failed writer))
               (why (and failed
                         (format "%d of its lessons could not be composed (%s)" (length failed)
                                 (mapconcat (lambda (entry)
                                              (or (plist-get (horizon-course-lesson course (car entry)) :title) (car entry)))
                                            failed "; ")))))
          (run-hook-with-args 'horizon-author-progress-functions course
                              (if why (concat "Stopped: " why) "Every lesson is ready"))
          (when (gethash 'done writer) (funcall (gethash 'done writer) (and (null why) course) why)))))))

(defun horizon-author-rest (course &optional done)
  "Compose every lesson of COURSE that has no steps yet.
`horizon-author-width' of them at a time, in their order; one that cannot
be made is tried once more and then left out, the others still follow.
DONE is called with the course when all are made, or with nil and why."
  (let ((writer (horizon-author--writer (plist-get course :id) t)))
    (puthash 'all t writer) (puthash 'done done writer)
    (puthash 'failed nil writer) (puthash 'tried nil writer)
    (horizon-author--more (plist-get course :id))))

(defun horizon-author-stop (course)
  "Compose no further lessons of COURSE; those under way are still finished.
What is there stays; the rest can be composed later."
  (when-let* ((writer (horizon-author--writer (plist-get course :id))))
    (puthash 'all nil writer) (puthash 'done nil writer)
    (run-hook-with-args 'horizon-author-progress-functions course
                        "Stopped; the lessons under way are still finished")
    t))

(defun horizon-author-want (course lesson callback)
  "Have LESSON of COURSE composed now, ahead of the others.
If it is being composed already, that is waited for: it is not asked for
twice.  CALLBACK gets the course with the lesson in it, or nil and why."
  (let* ((id (plist-get course :id)) (lesson-id (plist-get lesson :id)) (writer (horizon-author--writer id t)))
    (push callback (alist-get lesson-id (gethash 'waiting writer) nil nil #'equal))
    (unless (member lesson-id (gethash 'flying writer))
      (puthash 'failed (cl-remove lesson-id (gethash 'failed writer) :key #'car :test #'equal) writer)
      (horizon-author--fly course lesson-id))))

(provide 'horizon-author)
;;; horizon-author.el ends here
