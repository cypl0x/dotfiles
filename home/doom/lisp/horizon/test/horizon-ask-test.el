;;; horizon-ask-test.el --- Tests for asking about what is on screen -*- lexical-binding: t; -*-

;;; Commentary:

;; Run: emacs -Q --batch -l horizon-ask-test.el -f ert-run-tests-batch-and-exit
;; Everything in here is invented; no model is asked.

;;; Code:

(require 'ert)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
;; The session tests bring the garden course and the fresh state.
(require 'horizon-session-test
         (expand-file-name "horizon-session-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'horizon-ask)

(defmacro horizon-ask-test--with (answers &rest body)
  "Run BODY in a session of the garden course; the model answers with ANSWERS in turn.
What was sent is in `sent', newest first, as (PROMPT . SYSTEM)."
  (declare (indent 1))
  `(horizon-test--with-state
     (let* ((sent nil)
            (replies ,answers)
            (horizon-ask--threads (make-hash-table :test #'equal))
            (horizon-author-function
             (lambda (prompt system callback)
               (push (cons prompt system) sent)
               (funcall callback (pop replies) nil)))
            (course (horizon-test--course))
            (lesson (horizon-course-lesson course "light")))
       (ignore sent)
       (horizon-course-write course)
       (horizon-session-start course lesson)
       (unwind-protect (with-current-buffer "*horizon*" ,@body)
         (when (get-buffer horizon-ask-buffer) (kill-buffer horizon-ask-buffer))))))

(defconst horizon-ask-test--reply
  "{\"answer\": {\"type\": \"stack\", \"children\": [{\"type\": \"text\", \"text\": \"South beds get the noon sun.\"}]}}")

(ert-deftest horizon/ask-is-there-again-in-the-next-emacs ()
  (horizon-ask-test--with (list horizon-ask-test--reply horizon-ask-test--reply)
    (horizon-ask-about 'explain)
    (should (file-exists-p (horizon-ask--file)))
    ;; A new Emacs: nothing in memory, the file is all there is.
    (clrhash horizon-ask--threads)
    (setq horizon-ask--loaded nil)
    (let* ((thread (horizon-ask--thread (horizon-ask-context)))
           (turns (plist-get thread :turns)))
      (should (= 1 (length turns)))
      (should (plist-get (car turns) :tree))
      (should-not (plist-member thread :origin))
      ;; The next question is told what was answered before.
      (horizon-ask-about 'example)
      (should (string-match-p "South beds get the noon sun" (car (car sent))))
      (should (= 2 (length (plist-get thread :turns)))))
    ;; Only so much is kept.
    (let ((horizon-ask-remembered '(150 . 1)))
      (horizon-ask--save)
      (setq horizon-ask--loaded nil)
      (should (= 1 (length (plist-get (horizon-ask--thread (horizon-ask-context)) :turns)))))))

(ert-deftest horizon/tutor-made-by-wish-answers-with-what-it-knows ()
  (horizon-ask-test--with
      (list "{\"name\": \"Mara\", \"icon\": \"🦉\", \"role\": \"A gardener of thirty years\", \"manner\": \"Patient, dry.\", \"rules\": [\"Ask what was seen first.\"], \"mantra\": \"Look at the plant.\", \"language\": \"English\"}"
            horizon-ask-test--reply horizon-ask-test--reply)
    (let ((horizon-tutor-directory (expand-file-name "tutors/" root)))
      ;; The plain tutor, with the manner wished for.
      (horizon-set-pref :tutor "with dry humour")
      (should (equal (horizon-tutor-label) "The tutor"))
      (should (string-match-p "as the learner wished: with dry humour" (horizon-tutor-persona)))
      ;; One made by a wish, with something to know.
      (horizon-new-tutor "a patient old gardener" "Tomatoes want eight hours of sun.\n* A heading of its own\nBeans climb.")
      (should (string-match-p "patient old gardener" (car (car sent))))
      (let ((tutor (horizon-tutor "mara")))
        (should (equal "Mara" (plist-get tutor :name)))
        (should (equal '("Ask what was seen first.") (plist-get tutor :rules)))
        (should (equal "Patient, dry." (plist-get tutor :manner)))
        (should (string-match-p "Beans climb" (plist-get tutor :knowledge)))
        ;; Written and read again it is the same.
        (should (equal (horizon-tutor-text tutor)
                       (horizon-tutor-text (horizon-tutor-read (horizon-tutor-write tutor))))))
      ;; It answers from now on: its name, its rules and what it knows are told.
      (should (equal (horizon-pref :tutor-id) "mara"))
      (should (equal (horizon-tutor-label) "🦉 Mara"))
      (horizon-ask-about 'explain)
      (let ((system (cdr (car sent))))
        (should (string-match-p "You are Mara: A gardener of thirty years" system))
        (should (string-match-p "Ask what was seen first" system))
        (should (string-match-p "<knowledge>\nTomatoes want eight hours" system))
        (should (string-match-p "with dry humour" system)))
      (with-current-buffer horizon-ask-buffer
        (should (string-match-p "🦉 Mara" (buffer-string))))
      ;; None chosen: the plain tutor again.  A course can name its own.
      (horizon-choose-tutor "")
      (should-not (horizon-pref :tutor-id))
      (should-not (string-match-p "Mara" (or (horizon-tutor-persona) "")))
      (should (string-match-p "You are Mara" (horizon-tutor-persona "Mara")))
      (should (equal "How you are, as the learner wished: strict"
                     (let ((horizon--state (horizon--fresh-state))) (horizon-tutor-persona "strict")))))))

(ert-deftest horizon/ask-knows-where-the-learner-is ()
  (horizon-ask-test--with (list horizon-ask-test--reply)
    (horizon-session-continue)
    (let ((place (cddr (horizon-ui--place '("q1" . 1)))))
      (horizon-ask-about 'explain place)
      (let ((prompt (car (car sent))) (system (cdr (car sent))))
        ;; Nothing of this was typed by the learner.
        (should (string-match-p "Course: A garden (topic: growing vegetables)" prompt))
        (should (string-match-p "Lesson: Light. Objective: Choose the bed for a plant." prompt))
        (should (string-match-p "Which bed for tomatoes" prompt))
        (should (string-match-p "not answered yet" prompt))
        (should (string-match-p "What the learner points at" prompt))
        (should (string-match-p "North" prompt))
        (should (string-match-p "Explain this to me" prompt))
        ;; An open exercise is not given away.
        (should (string-match-p "NOT answered yet" system))
        (should (string-match-p "catalog of parts" system))))
    ;; The answer is shown beside the lesson, made of parts.
    (with-current-buffer horizon-ask-buffer
      (should (string-match-p "South beds get the noon sun" (buffer-string)))
      (should (string-match-p "Explain this" (buffer-string))))))

(ert-deftest horizon/ask-is-about-what-is-selected ()
  (horizon-ask-test--with (list horizon-ask-test--reply horizon-ask-test--reply)
    (horizon-session-continue)
    (transient-mark-mode 1)
    (goto-char (point-min))
    (search-forward "Which bed")
    (set-mark (match-beginning 0))
    (end-of-line)
    (activate-mark)
    (let ((selected (horizon-ui-selection)))
      (should (string-prefix-p "Which bed" selected))
      (horizon-ask-about 'explain)
      (let ((prompt (car (car sent))))
        (should (string-match-p "What the learner has selected on the screen" prompt))
        (should (string-match-p (regexp-quote (concat "exactly these words:\n" selected)) prompt))
        ;; Everything else is known as without a selection.
        (should (string-match-p "Lesson: Light" prompt)))
      ;; What was selected has been taken.
      (should-not (region-active-p))
      (with-current-buffer horizon-ask-buffer
        (should (string-match-p "“Which bed" (buffer-string)))))
    ;; Without a selection it is the text the cursor is on: no place of
    ;; its own, and yet something to ask about.
    (goto-char (point-min))
    (search-forward "Which bed")
    (horizon-ui--follow)
    (should-not (horizon-ui-focused))
    (should (horizon-ask--focused))
    (horizon-ask-about 'example)
    (should (string-match-p "What the learner points at" (car (car sent))))))

(ert-deftest horizon/ask-follows-up-in-one-conversation ()
  (horizon-ask-test--with (list horizon-ask-test--reply
                                "{\"answer\": {\"type\": \"text\", \"text\": \"Because the sun stands in the south at noon.\"}}")
    (horizon-session-continue)
    (horizon-ui-run '(answer "q1" 0))
    (horizon-ui-run '(check "q1"))
    (horizon-ask-about 'explain)
    (horizon-ask-about 'deeper)
    (let ((prompt (car (car sent))) (system (cdr (car sent))))
      (should (string-match-p "Earlier in this conversation" prompt))
      (should (string-match-p "South beds get the noon sun" prompt))
      (should (string-match-p "credit 1.0 of 1" prompt))
      ;; Answered: nothing to hold back any more.
      (should-not (string-match-p "NOT answered yet" system)))
    (let ((thread (gethash '("garden" "light") horizon-ask--threads)))
      (should (= 2 (length (plist-get thread :turns))))
      (should (= 1 (plist-get thread :at))))
    ;; A question asked from inside an answer goes on in the same conversation
    ;; and still knows the lesson.
    (with-current-buffer horizon-ask-buffer
      (let ((horizon-author-function (lambda (prompt _system _callback) (push (cons prompt nil) sent))))
        (horizon-ask-about 'example))
      (should (string-match-p "Course: A garden" (car (car sent))))
      (should (string-match-p "Your last answer, as the learner sees it now" (car (car sent))))
      (should (= 3 (length (plist-get (gethash '("garden" "light") horizon-ask--threads) :turns))))
      (horizon-ask-back))
    (with-current-buffer horizon-ask-buffer
      (should (string-match-p "2 of 3" (buffer-string)))
      (should (string-match-p "sun stands in the" (buffer-string)))
      ;; The way on is not what was asked about.
      (should (string-match-p "Step 2" (buffer-string)))
      (horizon-ask-back)
      (should (string-match-p "1 of 3" (buffer-string)))
      (should (string-match-p "noon sun" (buffer-string))))))

(ert-deftest horizon/ask-keeps-an-answer-in-the-course ()
  (horizon-ask-test--with (list horizon-ask-test--reply)
    (horizon-session-continue)
    (horizon-ask-about 'example)
    (with-current-buffer horizon-ask-buffer (horizon-ask-keep))
    ;; It is in the file, and steps are still steps.
    (let* ((read (horizon-course "garden")) (kept (plist-get (horizon-course-lesson read "light") :kept)))
      (should (= 1 (length kept)))
      (should (equal "Another example" (plist-get (car kept) :question)))
      (should (= 3 (length (plist-get (horizon-course-lesson read "light") :steps)))))
    ;; A conversation started afresh, as after a restart and without a model, has it.
    (clrhash horizon-ask--threads)
    (setq horizon-author-function (lambda (&rest _) (error "No model here")))
    (horizon-ask-earlier)
    (with-current-buffer horizon-ask-buffer
      (should (string-match-p "kept" (buffer-string)))
      (should (string-match-p "South beds get the noon sun" (buffer-string))))))

(ert-deftest horizon/ask-takes-plain-words-for-an-answer ()
  (horizon-ask-test--with (list "The sun is in the south." nil)
    (horizon-ask-about 'simpler)
    (with-current-buffer horizon-ask-buffer
      (should (string-match-p "The sun is in the south" (buffer-string))))
    (horizon-ask-about 'simpler)
    (with-current-buffer horizon-ask-buffer
      (should (string-match-p "No answer came" (buffer-string))))))

(ert-deftest horizon/ask-is-in-the-menu-of-every-place ()
  (horizon-ask-test--with nil
    (horizon-session-continue)
    (let ((items (horizon-ui--menu-items (cddr (horizon-ui--place '("q1" . 0))))))
      (dolist (kind horizon-ask-kinds)
        (should (assoc (format "Ask: %s" (nth 2 kind)) items))))))

(ert-deftest horizon/ask-from-any-buffer ()
  (horizon-ask-test--with (list horizon-ask-test--reply)
    (with-temp-buffer
      (rename-buffer "beds.txt" t)
      (insert "The north bed lies in the shade.\nThe south bed has sun all day.\n")
      (goto-char (point-min))
      (horizon-ask-about 'explain nil "north bed")
      (let ((prompt (car (car sent))))
        (should (string-match-p "Emacs buffer \"beds.txt" prompt))
        (should (string-match-p "north bed" prompt))
        (should (string-match-p "south bed has sun" prompt))))))

(ert-deftest horizon/the-tutor-is-told-what-never-changes-first ()
  "What is the same for every question (most of it: the catalog) comes first,
so that the model reads it from its cache; who answers, what is open on the
screen and what is known of the learner come after it."
  (horizon-ask-test--with nil
    (let ((plain (horizon-ask--system nil))
          (now (horizon-ask--system '(:open t :profile "knows what a bed is" :tutor "strict, and brief"))))
      (should (string-prefix-p "You are the tutor of one learner" plain))
      (should (string-suffix-p (horizon-ui-catalog) plain))
      (should (string-prefix-p plain now))
      (let ((rest (substring now (length plain))))
        (should (string-match-p "strict, and brief" rest))
        (should (string-match-p "NOT answered yet" rest))
        (should (string-match-p "knows what a bed is" rest))))))

(provide 'horizon-ask-test)
;;; horizon-ask-test.el ends here
