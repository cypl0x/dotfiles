;;; horizon-ui-exercise.el --- The parts that ask and judge -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Exercises: parts the learner answers and that judge the answer.  All of
;; them work the same way, so whoever shows them (a lesson, a review) need
;; not know one from the other:
;;
;; - What the learner entered is what the part holds, like any input.
;; - `check' judges it: the part's :grade function gives a credit from 0 to
;;   1 and words about the answer.  After that the part holds, under its
;;   name followed by /checked, /credit and /feedback, how it went, and is
;;   locked.  Other parts can wait for that: a text with the property
;;   `when' set to ["state", "q1/checked"] appears once q1 was checked,
;;   which is how a prediction is followed by what really happens.
;; - Hints come in stages, by asking or after a while; they are part of the
;;   exercise, so they are there without a connection.
;;
;; `goal' is the open one: any parts (sliders, a graph, inputs) and a
;; condition on what they hold.  With it an exercise can be anything that
;; can be composed.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui-draw)
(require 'horizon-ui-parts)

(declare-function horizon-ui-held "horizon-ui-view")
(declare-function horizon-ui-hold "horizon-ui-view")
(declare-function horizon-ui-run "horizon-ui-view")
(declare-function horizon-ui-render "horizon-ui-view")
(defvar horizon-ui--focus)
(defvar horizon-ui--index)
(defvar horizon-ui--values)
(defvar horizon-ui-host)

(eval-and-compile
  (defconst horizon-ui-exercise-props
    '((prompt text "What is asked.  One question, in the learner's words." :required t :live t)
      (concept string "The concept it tests, as a short name in small letters with dashes.")
      (hints (list text) "Hints in stages: the first nudges, the last nearly says it.")
      (explain text "Why the right answer is right; shown after the check."))
    "The properties every exercise has."))

(defmacro horizon-ui-define-exercise (name doc &rest plist)
  "Define the exercise NAME, described by DOC.
PLIST is as for `horizon-ui-define', with :props added to those every
exercise has, and besides: :body, a function of the node, the context and
whether it is locked, that draws where the answer is given; :grade, a
function of the node and what it holds that returns (CREDIT . WORDS);
:ready, a function of the node and what it holds, non-nil when there is an
answer to check; :solution, a function of the node that says the answer;
:check, a function of the node that returns the action of its check, where
that is more than judging at once."
  (declare (indent 2) (doc-string 2))
  (let ((props (plist-get plist :props)))
    `(horizon-ui-define ,name ,doc
       :group exercise
       :props (,@horizon-ui-exercise-props ,@props)
       :draw #'horizon-ui-exercise-draw
       ,@(cl-loop for (key value) on plist by #'cddr
                  unless (memq key '(:props :group :draw))
                  append (list key value)))))

;;;; What an exercise holds

(defun horizon-ui-exercise-p (node)
  "Non-nil when NODE is an exercise."
  (eq 'exercise (plist-get (horizon-ui-part (horizon-ui-type node)) :group)))

(defun horizon-ui-exercises (tree)
  "The exercises in TREE, in order."
  (let (found)
    (horizon-ui-walk tree (lambda (node) (when (horizon-ui-exercise-p node) (push node found))))
    (nreverse found)))

(defun horizon-ui--sub (id what) (format "%s/%s" id what))

(defun horizon-ui-exercise-checked-p (id)
  "Non-nil when the exercise ID of this view was checked."
  (horizon-ui-held (horizon-ui--sub id "checked")))

(defun horizon-ui-exercise-credit (id)
  "The credit the exercise ID of this view got, from 0 to 1, or nil."
  (horizon-ui-held (horizon-ui--sub id "credit")))

(defun horizon-ui-exercise-reset (id)
  "Let the exercise ID of this view be answered anew."
  (dolist (key (list id (horizon-ui--sub id "checked") (horizon-ui--sub id "credit")
                     (horizon-ui--sub id "feedback") (horizon-ui--sub id "shown")
                     (horizon-ui--sub id "waiting") (horizon-ui--sub id "self")
                     (horizon-ui--sub id "judged") (horizon-ui--sub id "met")))
    (remhash key horizon-ui--values)))

(defun horizon-ui--node (id) (and horizon-ui--index (gethash id horizon-ui--index)))

(defun horizon-ui--check-action (node)
  "The action that checks the exercise NODE."
  (let ((own (plist-get (horizon-ui-part (horizon-ui-type node)) :check)))
    (if own (funcall own node) (list 'check (horizon-ui-id node)))))

;;;; Actions

(horizon-ui-define-action answer (id value)
  "[\"answer\", ID, VALUE]: the exercise ID holds VALUE; the keyboard goes to its check."
  (horizon-ui-hold id value)
  (setq horizon-ui--focus (cons id "check")))

(horizon-ui-define-action check (id)
  "[\"check\", ID]: the exercise ID is judged and locked."
  (when-let* ((node (horizon-ui--node id))
              (part (horizon-ui-part (horizon-ui-type node)))
              ((not (horizon-ui-exercise-checked-p id))))
    (pcase-let* ((value (horizon-ui-held id))
                 (`(,credit . ,words)
                  (condition-case err (funcall (plist-get part :grade) node value)
                    (error (cons 0 (format "This could not be judged: %s" (error-message-string err))))))
                 (credit (min 1.0 (max 0.0 (float (if (numberp credit) credit (if credit 1 0)))))))
      (horizon-ui-hold (horizon-ui--sub id "checked") t)
      (horizon-ui-hold (horizon-ui--sub id "credit") credit)
      (horizon-ui-hold (horizon-ui--sub id "feedback") words)
      (when-let* ((graded (plist-get horizon-ui-host :graded)))
        (funcall graded node credit)))))

(horizon-ui-define-action settle (id value)
  "[\"settle\", ID, VALUE]: the exercise ID holds VALUE and is judged at once.
For an answer that leaves nothing to think over again, like saying how
well one knew something."
  (horizon-ui-hold id value)
  (funcall (plist-get (alist-get 'check horizon-ui-actions) :run) id))

(horizon-ui-define-action hint (id)
  "[\"hint\", ID]: one more hint of the exercise ID is shown."
  (let ((key (horizon-ui--sub id "hints")))
    (horizon-ui-hold key (min (length (horizon-ui-prop (horizon-ui--node id) :hints))
                              (1+ (or (horizon-ui-held key) 0))))))

(horizon-ui-define-action move (id item by)
  "[\"move\", ID, ITEM, BY]: in the order ID holds, ITEM moves BY places."
  (let* ((order (copy-sequence (horizon-ui-held id)))
         (at (cl-position item order :test #'equal))
         (to (and at (+ at by))))
    (when (and to (>= to 0) (< to (length order)))
      (setf (nth at order) (nth to order) (nth to order) item)
      (horizon-ui-hold id order))))

(horizon-ui-define-action assign (id row count by)
  "[\"assign\", ID, ROW, COUNT, BY]: row ROW of ID takes the next of COUNT choices."
  (let* ((value (copy-sequence (horizon-ui-held id)))
         (now (nth row value)))
    (while (<= (length value) row) (setq value (append value (list nil))))
    (setf (nth row value) (if now (mod (+ now by) count) (if (> by 0) 0 (1- count))))
    (horizon-ui-hold id value)))

(horizon-ui-define-action put (id row choice)
  "[\"put\", ID, ROW, CHOICE]: row ROW of ID takes the choice with the number CHOICE."
  (let ((value (copy-sequence (horizon-ui-held id))))
    (while (<= (length value) row) (setq value (append value (list nil))))
    (setf (nth row value) choice)
    (horizon-ui-hold id value)))

(horizon-ui-define-action fill (id gap prompt)
  "[\"fill\", ID, GAP, PROMPT]: the learner types what goes into gap GAP of ID."
  (let ((value (copy-sequence (horizon-ui-held id))))
    (while (<= (length value) gap) (setq value (append value (list nil))))
    (setf (nth gap value) (read-string (concat prompt ": ") (nth gap value)))
    (horizon-ui-hold id value)
    ;; On to the next gap that is still empty, or to the check.
    (let* ((node (and horizon-ui--index (gethash id horizon-ui--index)))
           (count (if node (cl-count-if #'listp (horizon-ui--gaps (horizon-ui-prop node :text "")))
                    (length value)))
           (next (cl-loop for n below count
                          unless (let ((v (nth n value))) (and (stringp v) (not (string-empty-p v))))
                          return n)))
      (setq horizon-ui--focus (cons id (if next (format "gap-%d" next) "check"))))))

(horizon-ui-define-action fill-word (id word gaps)
  "[\"fill-word\", ID, WORD, GAPS]: WORD goes into the first empty one of the GAPS of ID."
  (let ((value (copy-sequence (horizon-ui-held id))))
    (while (< (length value) gaps) (setq value (append value (list nil))))
    (let ((at (or (cl-position-if (lambda (v) (or (null v) (equal v ""))) value) 0)))
      (setf (nth at value) word))
    (horizon-ui-hold id value)))

(horizon-ui-define-action empty (id gap)
  "[\"empty\", ID, GAP]: gap GAP of ID is emptied."
  (let ((value (copy-sequence (horizon-ui-held id))))
    (when (< gap (length value)) (setf (nth gap value) nil))
    (horizon-ui-hold id value)))

(horizon-ui-define-action capture (id)
  "[\"capture\", ID]: the keys the learner presses next are what ID holds."
  (horizon-ui-hold id (key-description (read-key-sequence-vector "Press the keys: ")))
  (setq horizon-ui--focus (cons id "check")))

;;;; Drawing an exercise

(defun horizon-ui--button (label node sub action does &optional face)
  (horizon-ui-live (format " %s " label) node :sub sub :act action
                   :face (or face 'horizon-ui-chosen) :title label :does does))

(defun horizon-ui-exercise-draw (node context)
  "The exercise NODE as a block: what is asked, where to answer, how it went."
  (let* ((id (horizon-ui-id node))
         (part (horizon-ui-part (horizon-ui-type node)))
         (width (plist-get context :width))
         (checked (horizon-ui-state context (horizon-ui--sub id "checked")))
         (credit (or (horizon-ui-state context (horizon-ui--sub id "credit")) 0))
         (value (horizon-ui-state context id))
         (hints (horizon-ui-prop node :hints))
         (shown (min (length hints) (or (horizon-ui-state context (horizon-ui--sub id "hints")) 0)))
         (ready (funcall (or (plist-get part :ready) (lambda (_node value) value)) node value)))
    (append
     (horizon-ui-prose (format "%s" (horizon-ui-value node :prompt context "")) width)
     (list "")
     (funcall (plist-get part :body) node context checked)
     (cl-loop for hint in hints for n from 1 to shown
              append (cons "" (mapcar (lambda (line) (concat (propertize "▌ " 'face 'horizon-ui-accent) line))
                                      (cons (propertize (format "Hint %d of %d" n (length hints))
                                                        'face '(bold horizon-ui-accent))
                                            (horizon-ui-prose hint (- width 2))))))
     (list "")
     (if (not checked)
         (list (concat
                (if ready
                    (horizon-ui--button "Check" node "check" (horizon-ui--check-action node)
                                        "see how it went")
                  (propertize " Check " 'face 'horizon-ui-slot))
                (when (< shown (length hints))
                  (concat "  " (horizon-ui--button (if (= shown 0) "Hint" "Another hint") node "hint"
                                                   (list 'hint id) "show a hint"
                                                   'horizon-ui-live)))))
       (let* ((face (cond ((>= credit 1) 'horizon-ui-good) ((<= credit 0) 'horizon-ui-bad) (t 'warning)))
              (bar (propertize "▌ " 'face face))
              (words (horizon-ui-state context (horizon-ui--sub id "feedback")))
              (solution (and (< credit 1) (plist-get part :solution)
                             (funcall (plist-get part :solution) node)))
              (explain (horizon-ui-prop node :explain)))
         (mapcar (lambda (line) (concat bar line))
                 (append
                  (list (propertize (cond ((>= credit 1) "✓ Right") ((<= credit 0) "✗ Not yet")
                                          (t (format "◐ Partly right (%d %%)" (round (* 100 credit)))))
                                    'face face))
                  (and words (not (string-empty-p words)) (horizon-ui-prose words (- width 2)))
                  (and solution
                       (horizon-ui-prose (concat "*Answer:* " solution) (- width 2)))
                  (and explain (cons "" (horizon-ui-prose explain (- width 2)))))))))))

;;;; Helpers

(defun horizon-ui-same-p (given wanted &optional exact)
  "Non-nil when GIVEN counts as WANTED.
Unless EXACT, case and spaces do not matter."
  (and (stringp given) (stringp wanted)
       (if exact (string= (string-trim given) (string-trim wanted))
         (cl-flet ((plain (s) (downcase (string-trim (replace-regexp-in-string "[ \t\n]+" " " s)))))
           (string= (plain given) (plain wanted))))))

(defvar-local horizon-ui-salt nil
  "What a view adds to the seed of every mixing, so that the same
exercise shown a second time is not mixed the same way.")

(defun horizon-ui-shuffled (count seed &optional plain)
  "The numbers below COUNT in an order that is always the same for SEED.
The order written is never the result, unless PLAIN is non-nil: for
things to put in order it would give the answer away, for options to
choose from it is as good as any."
  (let ((state (logand (sxhash-equal (if horizon-ui-salt (list seed horizon-ui-salt) seed)) #xffffff))
        (order (number-sequence 0 (1- count))))
    (cl-loop for n from (1- count) downto 1
             do (setq state (logand (+ (* state 1103515245) 12345) #x7fffffff))
             (let ((other (mod (/ state 65536) (1+ n))))
               (cl-rotatef (nth n order) (nth other order))))
    ;; An order that gives the answer away is no question.
    (if (and (not plain) (> count 1) (equal order (number-sequence 0 (1- count))))
        (append (cdr order) (list (car order)))
      order)))

;;;; pick

(defun horizon-ui--right-options (node)
  (cl-loop for option in (horizon-ui-prop node :options) for n from 0
           when (plist-get option :right) collect n))

(horizon-ui-define-exercise pick
    "A question with options to choose from; one is right, or several when
`many' is set.  Every wrong option needs a `why' that names the mistake
someone who chooses it makes, as feedback to them.  Options are alike in
length and form; none is \"all of the above\".  Never ask what the lesson
did not teach."
  :props ((options (list (object (text text "The option." :required t)
                                 (right boolean "Whether it is right." :default nil)
                                 (why text "Shown to who chose it: the mistake behind it, or why it holds.")))
                   "The options, two to five." :required t)
          (many boolean "Several are right and all of them are to be chosen." :default nil)
          (fixed boolean "The options are shown in the order written: for a scale or a sequence.
Otherwise they are mixed each time, so the place of the right one says nothing." :default nil)
          (code boolean "The options are code: set letter by letter." :default nil))
  :example (:type pick :props (:prompt "What does `(car '(a b c))` return?" :concept "car-cdr"
                               :options ((:text "`a`" :right t :why "The first element.")
                                         (:text "`(a)`" :why "That would be a list; `car` gives the element itself.")
                                         (:text "`(b c)`" :why "That is the rest, which `cdr` gives."))
                               :explain "`car` returns the first element of a list."))
  :ready (lambda (node value) (if (horizon-ui-prop node :many) (consp value) (integerp value)))
  :solution (lambda (node)
              (mapconcat (lambda (n) (plist-get (nth n (horizon-ui-prop node :options)) :text))
                         (horizon-ui--right-options node) "; "))
  :grade (lambda (node value)
           (let ((options (horizon-ui-prop node :options)) (right (horizon-ui--right-options node)))
             (if (horizon-ui-prop node :many)
                 (let* ((hits (length (cl-intersection value right)))
                        (false (length (cl-set-difference value right)))
                        (credit (/ (max 0 (- hits false)) (float (max 1 (length right))))))
                   (cons credit
                         (string-join
                          (delq nil (mapcar (lambda (n) (plist-get (nth n options) :why))
                                            (sort (copy-sequence (cl-set-exclusive-or value right)) #'<)))
                          "\n\n")))
               (cons (if (memq value right) 1 0)
                     (plist-get (nth value options) :why)))))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node)) (value (horizon-ui-state context id))
                 (many (horizon-ui-prop node :many))
                 (right (horizon-ui--right-options node))
                 (chosen (lambda (n) (if many (memq n value) (eql n value)))))
            (horizon-ui-option-lines
             node context
             (mapcar (lambda (option) (plist-get option :text)) (horizon-ui-prop node :options))
             :multi many :chosen chosen
             ;; Measured: the model wrote the right option first in 27 of 30.
             :order (unless (horizon-ui-prop node :fixed)
                      (horizon-ui-shuffled (length (horizon-ui-prop node :options)) id t))
             :act (and (not locked)
                       (lambda (n) (if many (list 'flip id n) (list 'answer id n))))
             :mark (and locked
                        (lambda (n) (cond ((and (funcall chosen n) (memq n right)) 'good)
                                          ((funcall chosen n) 'bad)
                                          ((and many (memq n right)) 'good))))))))

;;;; gaps

(defun horizon-ui--gaps (text)
  "TEXT in pieces: strings, and for each gap {{a|b}} a list of what fits."
  (let ((at 0) pieces)
    (while (string-match "{{\\([^}]*\\)}}" text at)
      ;; The end first: splitting below matches again.
      (let ((end (match-end 0)) (inside (match-string 1 text)))
        (push (substring text at (match-beginning 0)) pieces)
        (push (mapcar #'string-trim (split-string inside "|")) pieces)
        (setq at end)))
    (push (substring text at) pieces)
    (nreverse pieces)))

(horizon-ui-define-exercise gaps
    "A text with gaps to fill.  Write each gap into the text as {{answer}},
or {{answer|other answer}} when more than one fits.  With a `bank', the
words are chosen from it, which is easier; without, they are typed.  Good
for code with a missing piece and for the exact word of a definition."
  :props ((text string "The text with its gaps as {{answer}}." :required t)
          (bank (list string) "Words to choose from; include some that fit nowhere.")
          (code boolean "The text is code: set letter by letter, and judged exactly." :default nil))
  :example (:type gaps :props (:prompt "Complete the call that doubles every number."
                               :text "({{mapcar}} (lambda (n) (* 2 n)) '(1 2 3))" :code t
                               :concept "mapcar"))
  :ready (lambda (node value)
           (let ((count (cl-count-if #'listp (horizon-ui--gaps (horizon-ui-prop node :text "")))))
             (and (= (length value) count)
                  (cl-every (lambda (v) (and (stringp v) (not (string-empty-p v)))) value))))
  :solution (lambda (node)
              (mapconcat (lambda (piece) (if (listp piece) (car piece) piece))
                         (horizon-ui--gaps (horizon-ui-prop node :text "")) ""))
  :grade (lambda (node value)
           (let* ((wanted (cl-remove-if-not #'listp (horizon-ui--gaps (horizon-ui-prop node :text ""))))
                  (exact (horizon-ui-prop node :code))
                  (right (cl-loop for fits in wanted for given in value
                                  count (cl-some (lambda (fit) (horizon-ui-same-p given fit exact)) fits))))
             (cons (/ right (float (max 1 (length wanted)))) nil)))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node)) (value (horizon-ui-state context id))
                 (pieces (horizon-ui--gaps (horizon-ui-prop node :text "")))
                 (count (cl-count-if #'listp pieces))
                 (bank (horizon-ui-prop node :bank))
                 (exact (horizon-ui-prop node :code))
                 (n -1)
                 (text (mapconcat
                        (lambda (piece)
                          (if (stringp piece) piece
                            (cl-incf n)
                            (let* ((given (nth n value))
                                   (filled (and (stringp given) (not (string-empty-p given))))
                                   (shown (format " %s " (if filled given "____"))))
                              (cond (locked
                                     (propertize shown 'face
                                                 (if (cl-some (lambda (fit) (horizon-ui-same-p given fit exact)) piece)
                                                     'horizon-ui-good 'horizon-ui-bad)))
                                    (t (horizon-ui-live
                                        shown node :sub (format "gap-%d" n)
                                        :act (if (and bank filled) (list 'empty id n)
                                               (if bank (list 'say "Choose a word below")
                                                 (list 'fill id n (format "Gap %d" (1+ n)))))
                                        :face (if filled 'horizon-ui-chosen 'horizon-ui-slot)
                                        :title (format "Gap %d" (1+ n))
                                        :info (and filled given)
                                        :does (cond ((and bank filled) "empty it") (bank "choose a word below")
                                                    (t "type what goes here"))))))))
                        pieces ""))
                 (lines (split-string text "\n")))
            (append
             (if (horizon-ui-prop node :code)
                 (horizon-ui-frame lines (plist-get context :width))
               (cl-loop for line in lines append (or (horizon-ui-wrap line (plist-get context :width)) '(""))))
             (when (and bank (not locked))
               (list ""
                     (let ((k 0))
                       (mapconcat (lambda (word)
                                    (cl-incf k)
                                    (concat (if (<= k 9) (concat (horizon-ui-key (number-to-string k)) " ") "")
                                            (horizon-ui-live (format " %s " word) node :sub (format "word-%d" k)
                                                             :act (list 'fill-word id word count)
                                                             :digit (and (<= k 9) k)
                                                             :face (if (member word value)
                                                                       'horizon-ui-slot
                                                                     'horizon-ui-chosen)
                                                             :title "Word" :info word
                                                             :does "put it into the first empty gap")))
                                  bank "  "))))))))

;;;; type, number

(horizon-ui-define-exercise type
    "A question answered by typing a short text: a word, a name, a line of
code.  Give every way of writing the right answer in `accept'.  Harder than
choosing, because nothing is there to recognise."
  :props ((accept (list string) "Every text that counts as right." :required t)
          (code boolean "The answer is code and judged letter by letter." :default nil)
          (near (list (object (text string "A wrong answer many give." :required t)
                              (why text "What to tell who gave it." :required t)))
                "Wrong answers worth a word of their own."))
  :ready (lambda (_node value) (and (stringp value) (not (string-blank-p value))))
  :solution (lambda (node) (car (horizon-ui-prop node :accept)))
  :grade (lambda (node value)
           (let ((exact (horizon-ui-prop node :code)))
             (if (cl-some (lambda (fit) (horizon-ui-same-p value fit exact)) (horizon-ui-prop node :accept))
                 (cons 1 nil)
               (cons 0 (plist-get (cl-find-if (lambda (near) (horizon-ui-same-p value (plist-get near :text) exact))
                                              (horizon-ui-prop node :near))
                                  :why)))))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node)) (value (horizon-ui-state context id))
                 (shown (format " %s " (if (and (stringp value) (not (string-empty-p value))) value
                                         "type your answer"))))
            (list (if locked (propertize shown 'face 'horizon-ui-chosen)
                    (horizon-ui-live shown node :act (list 'ask id "Your answer")
                                     :face (if (stringp value) 'horizon-ui-chosen 'horizon-ui-slot)
                                     :title "Your answer" :info (and (stringp value) value)
                                     :does "type"))))))

(horizon-ui-define-exercise number
    "A question answered by a number: a result to work out, or an estimate.
`within' says how far off still counts; an estimate should allow some."
  :props ((answer number "The right number." :required t)
          (within number "How far from it still counts as right." :default 0)
          (unit string "The unit, written after the number."))
  :ready (lambda (_node value) (numberp value))
  :solution (lambda (node)
              (concat (horizon-ui-number (horizon-ui-prop node :answer))
                      (when-let* ((unit (horizon-ui-prop node :unit))) (concat " " unit))))
  :grade (lambda (node value)
           (let ((off (abs (- value (horizon-ui-prop node :answer)))))
             (cons (if (<= off (+ (horizon-ui-prop node :within 0) 1e-9)) 1 0)
                   (and (> off (horizon-ui-prop node :within 0))
                        (if (> value (horizon-ui-prop node :answer)) "Too high." "Too low.")))))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node)) (value (horizon-ui-state context id))
                 (shown (format " %s " (if (numberp value) (horizon-ui-number value) "type a number"))))
            (list (concat (if locked (propertize shown 'face 'horizon-ui-chosen)
                            (horizon-ui-live shown node :act (list 'ask-number id "Your answer")
                                             :face (if (numberp value) 'horizon-ui-chosen 'horizon-ui-slot)
                                             :title "Your answer"
                                             :info (and (numberp value) (horizon-ui-number value))
                                             :does "type a number"))
                          (when-let* ((unit (horizon-ui-prop node :unit))) (concat " " unit)))))))

;;;; order

(horizon-ui-define-exercise order
    "Things to put into the right order: the steps of a procedure, events,
sizes.  Write the items in the right order; they are shown mixed."
  :props ((items (list text) "The items, in the right order." :required t))
  :ready (lambda (_node _value) t)
  :solution (lambda (node)
              (let ((n 0))
                (mapconcat (lambda (item) (format "%d. %s" (cl-incf n) item))
                           (horizon-ui-prop node :items) "  ")))
  :grade (lambda (node value)
           (let* ((count (length (horizon-ui-prop node :items)))
                  (value (or value (horizon-ui-shuffled count (horizon-ui-id node))))
                  (right (cl-loop for item in value for n from 0 count (eql item n))))
             (cons (if (= right count) 1 (* 0.5 (/ right (float (max 1 count))))) nil)))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node)) (items (horizon-ui-prop node :items))
                 (order (or (horizon-ui-state context id) (horizon-ui-shuffled (length items) id)))
                 (width (- (plist-get context :width) 6)))
            (cl-loop
             for item in order for place from 0
             append (let* ((lines (horizon-ui-wrap (horizon-ui-markup (nth item items)) width))
                           (text (concat (format "%d. " (1+ place)) (car lines)))
                           (keys (list (cons 'left (list 'move id item -1))
                                       (cons 'right (list 'move id item 1)))))
                      (cons (cond (locked
                                   (propertize (concat (if (= item place) "✓ " "✗ ") text)
                                               'face (if (= item place) 'horizon-ui-good 'horizon-ui-bad)))
                                  (t (concat
                                      (horizon-ui-live "▲" node :sub (format "up-%d" item) :skip t
                                                       :act (list 'move id item -1) :title "Item"
                                                       :does "move it up")
                                      (horizon-ui-live "▼" node :sub (format "down-%d" item) :skip t
                                                       :act (list 'move id item 1) :title "Item"
                                                       :does "move it down")
                                      " "
                                      (horizon-ui-live text node :sub item :plain t :keys keys
                                                       :act (list 'move id item 1)
                                                       :title (format "Place %d" (1+ place))
                                                       :info (substring-no-properties (nth item items))
                                                       :does "move it down"))))
                            (horizon-ui-indent (cdr lines) 6)))))))

;;;; match, sort

(defun horizon-ui--assign-body (node context locked rows choices right order)
  "Rows that each take one of CHOICES.
ROWS are the words before; RIGHT says the right choice of each row; ORDER
is how the choices are numbered for the learner."
  (let* ((id (horizon-ui-id node)) (value (horizon-ui-state context id))
         (count (length choices))
         (row-width (min 40 (apply #'max 1 (mapcar #'string-width rows)))))
    (cl-loop
     for row in rows for n from 0
     collect (let* ((now (nth n value))
                    (choice (and now (nth (nth now order) choices)))
                    (shown (format " %s " (or choice "choose")))
                    (keys (list (cons 'left (list 'assign id n count -1))
                                (cons 'right (list 'assign id n count 1)))))
               (concat (horizon-ui-pad (truncate-string-to-width (horizon-ui-markup row) row-width nil nil "…")
                                       row-width)
                       (propertize "  →  " 'face 'horizon-ui-dim)
                       (cond (locked
                              (let ((good (and now (eql (nth now order) (nth n right)))))
                                (concat (propertize (concat (if good "✓" "✗") shown)
                                                    'face (if good 'horizon-ui-good 'horizon-ui-bad))
                                        (unless good
                                          (propertize (format "  (%s)" (nth (nth n right) choices))
                                                      'face 'horizon-ui-dim)))))
                             (t (horizon-ui-live shown node :sub n :keys keys
                                                 :act (list 'assign id n count 1)
                                                 ;; The menu names every choice: no stepping through.
                                                 :menu (cl-loop for at in order for k from 0
                                                                collect (cons (substring-no-properties
                                                                               (horizon-ui-markup (nth at choices)))
                                                                              (list 'put id n k)))
                                                 :face (if choice 'horizon-ui-chosen 'horizon-ui-slot)
                                                 :title (substring-no-properties row) :info choice
                                                 :does "take the next one"))))))))

(horizon-ui-define-exercise match
    "Pairs to bring together: a term and its meaning, a call and its
result, a cause and its effect.  Three to six pairs."
  :props ((pairs (list (object (left text "The one side." :required t)
                               (right text "What belongs to it." :required t)))
                 "The pairs." :required t))
  :ready (lambda (node value)
           (and (= (length value) (length (horizon-ui-prop node :pairs))) (cl-every #'integerp value)))
  :solution (lambda (node)
              (mapconcat (lambda (pair) (format "%s → %s" (plist-get pair :left) (plist-get pair :right)))
                         (horizon-ui-prop node :pairs) ";  "))
  :grade (lambda (node value)
           (let* ((count (length (horizon-ui-prop node :pairs)))
                  (order (horizon-ui-shuffled count (horizon-ui-id node)))
                  (right (cl-loop for now in value for n from 0 count (and now (eql (nth now order) n)))))
             (cons (/ right (float (max 1 count))) nil)))
  :body (lambda (node context locked)
          (let* ((pairs (horizon-ui-prop node :pairs)) (count (length pairs)))
            (horizon-ui--assign-body node context locked
                                     (mapcar (lambda (pair) (plist-get pair :left)) pairs)
                                     (mapcar (lambda (pair) (plist-get pair :right)) pairs)
                                     (number-sequence 0 (1- count))
                                     (horizon-ui-shuffled count (horizon-ui-id node))))))

(horizon-ui-define-exercise sort
    "Things to sort into a few groups: which of these are pure functions,
which have side effects.  Good for telling apart what is easily mixed up."
  :props ((groups (list string) "The groups, two to four." :required t)
          (items (list (object (text text "The thing." :required t)
                               (group integer "The number of its group, from 0." :required t)))
                 "The things to sort." :required t))
  :ready (lambda (node value)
           (and (= (length value) (length (horizon-ui-prop node :items))) (cl-every #'integerp value)))
  :solution (lambda (node)
              (let ((groups (horizon-ui-prop node :groups)))
                (mapconcat (lambda (item) (format "%s → %s" (plist-get item :text)
                                                  (nth (plist-get item :group) groups)))
                           (horizon-ui-prop node :items) ";  ")))
  :grade (lambda (node value)
           (let* ((items (horizon-ui-prop node :items))
                  (right (cl-loop for item in items for now in value
                                  count (eql now (plist-get item :group)))))
             (cons (/ right (float (max 1 (length items)))) nil)))
  :body (lambda (node context locked)
          (let ((items (horizon-ui-prop node :items)) (groups (horizon-ui-prop node :groups)))
            (horizon-ui--assign-body node context locked
                                     (mapcar (lambda (item) (plist-get item :text)) items)
                                     groups
                                     (mapcar (lambda (item) (plist-get item :group)) items)
                                     (number-sequence 0 (1- (length groups)))))))

;;;; recall

(horizon-ui-define-exercise recall
    "Something to bring back from memory before looking: the learner
thinks of the answer, turns it over, and says how well they knew it.  For
what simply has to be known; the review brings it back at growing
intervals."
  :props ((answer text "What is on the other side." :required t))
  :ready (lambda (_node value) (integerp value))
  :grade (lambda (_node value) (cons (pcase value (1 0) (2 0.5) (_ 1)) nil))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node))
                 (shown (horizon-ui-state context (horizon-ui--sub id "shown")))
                 (value (horizon-ui-state context id))
                 (width (plist-get context :width)))
            (cond
             ((not (or shown locked))
              (list (horizon-ui--button "Show the answer" node "show"
                                        (list 'set (horizon-ui--sub id "shown") t)
                                        "turn it over, once you have thought of it")))
             (t (append
                 (horizon-ui-frame (horizon-ui-prose (horizon-ui-prop node :answer "") (- width 4)) width)
                 (unless locked
                   (list ""
                         (concat
                          (propertize "How well did you know it?  " 'face 'horizon-ui-dim)
                          (mapconcat
                           (lambda (grade)
                             (concat (horizon-ui-key (number-to-string (car grade))) " "
                                     (horizon-ui-live (format " %s " (cadr grade)) node
                                                      :sub (format "grade-%d" (car grade))
                                                      :act (list 'settle id (car grade)) :digit (car grade)
                                                      :face (if (eql value (car grade)) 'horizon-ui-chosen
                                                              'horizon-ui-live)
                                                      :title (cadr grade) :info (nth 2 grade)
                                                      :does "say so")))
                           '((1 "Not at all" "It was gone.") (2 "Barely" "It took long or was half right.")
                             (3 "Well" "It came, with some thought.") (4 "At once" "No effort."))
                           "  "))))))))))

;;;; press

(horizon-ui-define-exercise press
    "Keys to press: the learner presses the key sequence that does what is
asked.  For keyboard commands, where the hands have to learn."
  :props ((keys (list string) "Every key sequence that counts, as Emacs writes it: C-x C-s." :required t))
  :ready (lambda (_node value) (stringp value))
  :solution (lambda (node) (car (horizon-ui-prop node :keys)))
  :grade (lambda (node value)
           (cons (if (cl-some (lambda (keys) (equal (key-description (kbd keys)) value))
                              (horizon-ui-prop node :keys))
                     1 0)
                 nil))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node)) (value (horizon-ui-state context id)))
            (list (cond ((and locked value) (mapconcat #'horizon-ui-key (split-string value " " t) " "))
                        (t (concat
                            (horizon-ui--button (if value "Press again" "Press the keys") node "press"
                                                (list 'capture id) "then press the keys")
                            (when value
                              (concat "   " (mapconcat #'horizon-ui-key (split-string value " " t) " "))))))))))

;;;; task: practice in a real buffer

(defconst horizon-ui-practice-buffer "*horizon-practice*")

(defvar-local horizon-ui--practice nil
  "In a practice buffer: the view's buffer, the task's id and its start text.")

(defun horizon-ui--practice-tidy (text)
  "TEXT as it is compared: no cursor mark, no blanks at line ends or around."
  (string-trim (replace-regexp-in-string "[ \t]+$" "" (string-replace "▮" "" (or text "")))))

(defun horizon-ui--practice-fill (start)
  "Put START into this buffer; the cursor goes where its ▮ is."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert start)
    (goto-char (point-min))
    (if (search-forward "▮" nil t) (delete-char -1) (goto-char (point-min)))
    (set-buffer-modified-p nil)))

(defun horizon-ui-practice-done ()
  "Hand what this practice buffer holds back to the lesson, which judges it."
  (interactive)
  (pcase-let ((`(,view ,id) horizon-ui--practice)
              (text (buffer-substring-no-properties (point-min) (point-max)))
              (buffer (current-buffer)))
    (unless (buffer-live-p view) (user-error "The lesson this belongs to is gone"))
    (when-let* ((window (get-buffer-window buffer)))
      (if (one-window-p) (switch-to-buffer view) (delete-window window)))
    (kill-buffer buffer)
    (when-let* ((window (get-buffer-window view))) (select-window window))
    (with-current-buffer view
      (horizon-ui-run (list 'answer id text))
      (horizon-ui-run (horizon-ui--check-action (horizon-ui--node id))))))

(defun horizon-ui-practice-restart ()
  "Put the practice buffer back to how the task began."
  (interactive)
  (horizon-ui--practice-fill (nth 2 horizon-ui--practice)))

(defun horizon-ui-practice-leave ()
  "Leave the practice buffer; the task stays open."
  (interactive)
  (let ((buffer (current-buffer)) (view (car horizon-ui--practice)))
    (when-let* ((window (get-buffer-window buffer)))
      (if (one-window-p) (when (buffer-live-p view) (switch-to-buffer view)) (delete-window window)))
    (kill-buffer buffer)))

(defvar horizon-ui-practice-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'horizon-ui-practice-done)
    (define-key map (kbd "C-c C-r") #'horizon-ui-practice-restart)
    (define-key map (kbd "C-c C-k") #'horizon-ui-practice-leave)
    map)
  "Keys of a practice buffer.")

(define-minor-mode horizon-ui-practice-mode
  "In a buffer made for a task: hand the result back to the lesson.
The buffer belongs to no file and is thrown away afterwards."
  :lighter " Practice" :keymap horizon-ui-practice-mode-map)

(horizon-ui-define-action practise (id)
  "[\"practise\", ID]: the practice buffer of the task ID opens below the lesson."
  (let* ((node (horizon-ui--node id)) (view (current-buffer))
         (writing (eq (horizon-ui-type node) 'write))
         ;; An answer in one's own words begins with what was written so far.
         (start (if writing (let ((held (horizon-ui-held id))) (if (stringp held) held ""))
                  (horizon-ui-prop node :start "")))
         (mode (intern (format "%s-mode" (horizon-ui-prop node :mode "text"))))
         (buffer (get-buffer-create horizon-ui-practice-buffer)))
    (with-current-buffer buffer
      ;; The mode the learner would have there, with their own keys.
      (if (and (commandp mode) (not (memq mode '(horizon-ui-practice-mode)))) (funcall mode) (text-mode))
      (horizon-ui--practice-fill start)
      (setq horizon-ui--practice (list view id start))
      (horizon-ui-practice-mode 1)
      (setq header-line-format
            (substitute-command-keys
             (concat (if writing " Your answer, in your own words."
                       " Practice buffer, nothing of yours is touched.")
                     "   \\[horizon-ui-practice-done] done   \\[horizon-ui-practice-restart] start over   \\[horizon-ui-practice-leave] leave"))))
    (pop-to-buffer buffer '((display-buffer-below-selected) (window-height . 0.45)))))

(horizon-ui-define-exercise task
    "A task done in a real buffer: the learner gets a practice buffer with
the start text in it and edits it with their own keys until it reads like
the goal.
For what the hands must learn in an editor: moving and changing text,
Org structure, refactoring a snippet.  The buffer belongs to no file and
is thrown away, so nothing of theirs is touched.  Say in the prompt what
to reach, not which keys to press, unless the keys are what is taught."
  :props ((start string "The text the buffer begins with.  Put ▮ where the cursor is to stand." :required t)
          (goal string "The text the buffer must hold in the end." :required t)
          (also (list string) "Other texts that count as done as well.")
          (mode string "The kind of buffer: text, org, emacs-lisp, python, …" :default "text"))
  :ready (lambda (_node value) (stringp value))
  :solution (lambda (node)
              (concat "the buffer reads: "
                      (string-join (split-string (horizon-ui--practice-tidy (horizon-ui-prop node :goal)) "\n") " ⏎ ")))
  :grade (lambda (node value)
           (let ((got (horizon-ui--practice-tidy value)))
             (if (cl-some (lambda (wanted) (string= got (horizon-ui--practice-tidy wanted)))
                          (cons (horizon-ui-prop node :goal) (horizon-ui-prop node :also)))
                 (cons 1 nil)
               (cons 0 "The buffer does not read as asked yet."))))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node)) (value (horizon-ui-state context id))
                 (lines (lambda (text)
                          (mapcar (lambda (line) (propertize (concat "  " line) 'face 'horizon-ui-code))
                                  (split-string text "\n")))))
            (append
             (funcall lines (horizon-ui-prop node :start ""))
             (list "")
             (if locked
                 (cons (propertize "What you made of it:" 'face 'horizon-ui-dim)
                       (funcall lines (or value "")))
               (list (horizon-ui--button (if value "Practise again" "Open the practice buffer") node "practise"
                                         (list 'practise id) "edit it there, then C-c C-c")))))))

;;;; write: an answer in one's own words

(defvar horizon-ui-judge-function nil
  "Judges an answer in the learner's own words, where the host has no :judge.
Called with the exercise's node, the answer and a callback; the callback
gets the credit from 0 to 1 and words for the learner, or nil and a word on
why nothing came.  Without one the learner compares for themselves.")

(horizon-ui-define-action judge (id)
  "[\"judge\", ID]: the tutor reads the answer the exercise ID holds.
Where no tutor can be reached the learner gets a model answer and what
counts in it, and says which of it their own answer has."
  (let* ((node (horizon-ui--node id)) (view (current-buffer))
         (judge (or (plist-get horizon-ui-host :judge) horizon-ui-judge-function))
         (key (lambda (what) (horizon-ui--sub id what)))
         (self (lambda (&optional why)
                 (horizon-ui-hold (funcall key "waiting") nil)
                 (horizon-ui-hold (funcall key "self") (if (stringp why) why t)))))
    (if (not judge) (funcall self)
      (horizon-ui-hold (funcall key "waiting") t)
      (condition-case err
          (funcall judge node (horizon-ui-held id)
                   (lambda (credit words &optional met)
                     (when (buffer-live-p view)
                       (with-current-buffer view
                         ;; Unless it was begun anew in the meantime.
                         (when (horizon-ui-held (funcall key "waiting"))
                           (if (numberp credit)
                               (progn (horizon-ui-hold (funcall key "waiting") nil)
                                      ;; Which points the tutor found, where it says.
                                      (when (and met (cl-every #'integerp met))
                                        (horizon-ui-hold (funcall key "met") met))
                                      (horizon-ui-hold (funcall key "judged") (cons credit words))
                                      (horizon-ui-run (list 'check id)))
                             (funcall self words)
                             (horizon-ui-render)))))))
        (error (funcall self (error-message-string err)))))))

(horizon-ui-define-action met (id point)
  "[\"met\", ID, POINT]: the learner says their answer has the point numbered POINT, or takes that back."
  (let* ((key (horizon-ui--sub id "met")) (met (horizon-ui-held key)))
    (horizon-ui-hold key (if (memq point met) (remq point met) (cons point met)))))

(horizon-ui-define-exercise write
    "A question answered in the learner's own words: a sentence or a few
that explain, compare, give a reason, say what would happen.  The tutor
reads the answer and says what holds and what is missing; without a
connection the learner compares it with the model answer, point by point.  The
hardest and most telling kind: for understanding, not for facts."
  :props ((answer text "A model answer, as good as a learner's could be." :required t)
          (points (list text) "What a good answer says, one short point each; it is judged by them."
                  :required t))
  :ready (lambda (node value)
           (and (stringp value) (not (string-blank-p value))
                (not (horizon-ui-held (horizon-ui--sub (horizon-ui-id node) "waiting")))))
  :check (lambda (node)
           (let ((id (horizon-ui-id node)))
             (if (or (horizon-ui-held (horizon-ui--sub id "self"))
                     (horizon-ui-held (horizon-ui--sub id "judged")))
                 (list 'check id)
               (list 'judge id))))
  :solution (lambda (node) (horizon-ui-prop node :answer))
  :grade (lambda (node _value)
           (let* ((id (horizon-ui-id node))
                  (judged (horizon-ui-held (horizon-ui--sub id "judged")))
                  (points (horizon-ui-prop node :points)))
             (or judged
                 (cons (/ (float (length (horizon-ui-held (horizon-ui--sub id "met"))))
                          (max 1 (length points)))
                       nil))))
  :body (lambda (node context locked)
          (let* ((id (horizon-ui-id node)) (value (horizon-ui-state context id))
                 (width (plist-get context :width))
                 (waiting (horizon-ui-state context (horizon-ui--sub id "waiting")))
                 (self (horizon-ui-state context (horizon-ui--sub id "self")))
                 (met (horizon-ui-state context (horizon-ui--sub id "met")))
                 (written (and (stringp value) (not (string-blank-p value))))
                 (points (horizon-ui-prop node :points)))
            (append
             (when written (horizon-ui-frame (horizon-ui-prose value (- width 4)) width "Your answer"))
             (cond
              (locked nil)
              (waiting (list "" (propertize "The tutor is reading your answer …" 'face 'horizon-ui-dim)))
              (t (list (horizon-ui--button (if written "Write it anew" "Write your answer")
                                           node "practise" (list 'practise id)
                                           "write it below, then C-c C-c"
                                           (and written 'horizon-ui-live)))))
             (when (and self (or (not locked) met))
               (append
                (unless locked
                  (append
                   (list "")
                   (horizon-ui-prose
                    (concat (if (stringp self) (format "The tutor could not be reached (%s). " self) "")
                            "Compare it with this answer, and mark what yours says too.")
                    width)
                   (list "")
                   (horizon-ui-frame (horizon-ui-prose (horizon-ui-prop node :answer "") (- width 4))
                                     width "An answer")))
                (list "")
                (cl-loop for point in points for n from 0
                         for has = (memq n met)
                         for lines = (horizon-ui-prose point (- width 4))
                         for mark = (if has "☑ " "☐ ")
                         collect (concat
                                  (if locked (propertize mark 'face (if has 'horizon-ui-good 'horizon-ui-dim))
                                    (horizon-ui-live mark node :sub (format "met-%d" n)
                                                     :act (list 'met id n)
                                                     :face (if has 'horizon-ui-chosen 'horizon-ui-live)
                                                     :title point
                                                     :info (if has "Your answer says this."
                                                             "Your answer does not say this.")
                                                     :does "mark"))
                                  " " (car lines))
                         append (mapcar (lambda (line) (concat "   " line)) (cdr lines)))))))))

;;;; goal

(horizon-ui-define-exercise goal
    "An exercise made of any parts: the learner works with what is inside
(sliders, a plot, a graph, inputs) until a condition on what those parts
hold is true.  `done' is that condition, an expression such as [\"between\",
[\"state\", \"rate\"], 7, 7.5].  With this, an exercise is whatever can be
composed: set the parameter so that the curve does something, choose the
node where the fault is, bring a system into a state."
  :children nodes
  :props ((done any "True when the goal is reached: an expression over the state." :required t :live t)
          (auto boolean "Judge by itself as soon as the goal is reached, without a check." :default nil)
          (missed text "What to say when it is checked and not reached."))
  :example (:type goal
            :props (:prompt "Set the rate so that the money doubles in ten years."
                    :done (:expr (between (pow (+ 1 (/ (state "r") 100)) 10) 1.98 2.05))
                    :concept "compound-interest")
            :children ((:type slider :id "r" :props (:label "Rate" :min 0 :max 12 :step 0.1 :value 2 :unit "%"))
                       (:type text :props (:text (:expr (concat "After ten years: "
                                                                (fixed (* 100 (pow (+ 1 (/ (state "r") 100)) 10)) 1)))))))
  :ready (lambda (_node _value) t)
  :grade (lambda (node _value)
           (let ((done (horizon-expr--truth
                        (horizon-ui-compute (horizon-ui-prop node :done)
                                            (list :state (lambda (name) (horizon-ui-held name)))))))
             (cons (if done 1 0) (and (not done) (horizon-ui-prop node :missed)))))
  :body (lambda (node context _locked)
          (horizon-ui-draw-children node context 1)))

(provide 'horizon-ui-exercise)
;;; horizon-ui-exercise.el ends here
