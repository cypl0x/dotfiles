;;; horizon-session-test.el --- Tests for courses and sessions -*- lexical-binding: t; -*-

;;; Commentary:

;; Run: emacs -Q --batch -l horizon-session-test.el -f ert-run-tests-batch-and-exit
;; Everything in here is invented.

;;; Code:

(require 'ert)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'horizon-session)
(require 'horizon-tutor)

(defun horizon-test--course ()
  "A small course about a garden."
  (list :id "garden" :title "A garden" :topic "growing vegetables"
        :summary "From seed to plate."
        :concepts '((:id "sun" :name "Sun" :summary "Plants need light."))
        :units
        (list
         (list :title "Light and water" :summary "What a plant needs."
               :lessons
               (list
                (list :id "light" :title "Light" :objective "Choose the bed for a plant."
                      :concepts '("sun") :scheme "Predict, then see."
                      :steps
                      (list
                       '(:type stack :children
                         ((:type text :props (:text "Plants turn light into sugar."))))
                       '(:type stack :children
                         ((:type pick :id "q1"
                           :props (:prompt "Which bed for tomatoes?" :concept "sun"
                                   :hints ("Think of noon.")
                                   :options ((:text "South" :right t :why "Yes.")
                                             (:text "North" :why "Too dark."))))))
                       '(:type stack :children
                         ((:type number :id "q2"
                           :props (:prompt "Hours of sun a tomato wants?" :concept "sun"
                                   :answer 8 :within 2))))))
                (list :id "water" :title "Water" :objective "Decide when to water."
                      :concepts '("water") :steps nil))))))

(defvar horizon--questions)

(defmacro horizon-test--with-state (&rest body)
  "Run BODY with the learner's state and courses in a fresh directory."
  (declare (indent 0))
  `(let* ((root (make-temp-file "horizon-test" t))
          (horizon-state-directory (expand-file-name "state/" root))
          (horizon-directory (expand-file-name "courses/" root))
          (horizon-tutor-directory (expand-file-name "tutors/" root))
          (horizon--state nil)
          (horizon--questions nil)
          (horizon--course-cache (make-hash-table :test #'equal))
          (horizon-home-function #'ignore))
     (unwind-protect (progn ,@body)
       (when (get-buffer "*horizon*")
         (with-current-buffer "*horizon*" (horizon-session--cancel-timer))
         (kill-buffer "*horizon*"))
       (delete-directory root t))))

(ert-deftest horizon/course-file-there-and-back ()
  (horizon-test--with-state
    (let* ((course (horizon-test--course))
           (file (horizon-course-write course))
           (read (horizon-course-read file)))
      (should (equal "A garden" (plist-get read :title)))
      (should (equal "growing vegetables" (plist-get read :topic)))
      (should (equal (plist-get course :concepts) (plist-get read :concepts)))
      (should (equal (mapcar (lambda (l) (plist-get l :id)) (horizon-course-lessons read)) '("light" "water")))
      (let ((lesson (horizon-course-lesson read "light")))
        (should (equal "Choose the bed for a plant." (plist-get lesson :objective)))
        (should (equal '("sun") (plist-get lesson :concepts)))
        (should (equal (plist-get (horizon-course-lesson course "light") :steps) (plist-get lesson :steps))))
      (should (equal "Light and water" (plist-get (car (plist-get read :units)) :title)))
      (should (equal "What a plant needs." (plist-get (car (plist-get read :units)) :summary)))
      ;; It reads as Org: headings for units, lessons and steps.
      (with-temp-buffer
        (insert-file-contents file)
        (should (re-search-forward "^\\* Light and water$" nil t))
        (should (re-search-forward "^\\*\\* Light$" nil t))
        (should (re-search-forward "^\\*\\*\\* Step 1$" nil t)))
      (should (equal (list read) (horizon-courses))))))

(ert-deftest horizon/course-given-away-and-taken-in ()
  (horizon-test--with-state
    (let* ((course (horizon-test--course))
           (out (expand-file-name "given.org" root)))
      (setq course (plist-put course :profile '(:knows "nothing of it")))
      (setq course (plist-put course :material "Notes of mine."))
      (let ((lesson (car (horizon-course-lessons course))))
        (plist-put lesson :steps
                   (append (plist-get lesson :steps)
                           (list '(:type text :props (:text (:lisp (concat "a" "b")))))))
        (setcdr (last lesson) (list :kept (list '(:question "What I asked")))))
      (horizon-course-write course)
      (setq course (horizon-course "garden"))
      (should (equal (mapcar #'car (horizon-course-lisp course))
                     (list (plist-get (car (horizon-course-lessons course)) :title))))
      ;; Given away: the lessons, nothing about the learner, no material.
      (horizon-course-export course out)
      (let ((text (with-temp-buffer (insert-file-contents out) (buffer-string))))
        (should (string-match-p "Step 1" text))
        (should-not (string-match-p "nothing of it\\|Notes of mine\\|What I asked" text)))
      ;; Their own course is as it was.
      (should (plist-get (horizon-course "garden") :profile))
      ;; Taken in: another name, no progress; asked once about the Emacs Lisp.
      (let* ((asked 0)
             (taken (cl-letf (((symbol-function 'read-multiple-choice)
                               (lambda (&rest _) (cl-incf asked) '(?w "without"))))
                      (horizon-import-course out))))
        (should (= asked 1))
        (should (equal (plist-get taken :id) "garden-2"))
        (should (= 2 (length (horizon-courses))))
        ;; Without: the lesson that brought it is empty, to be composed anew.
        (should (horizon-lesson-ready-p (car (horizon-course-lessons course))))
        (should-not (horizon-lesson-ready-p (car (horizon-course-lessons taken))))
        (should-not (horizon-course-lisp taken)))
      (let ((taken (horizon-import-course out 'with)))
        (should (equal (plist-get taken :id) "garden-3"))
        (should (horizon-course-lisp taken)))
      (should-error (horizon-import-course (expand-file-name "state/" root))))))

(ert-deftest horizon/energy-is-off-unless-wanted-and-comes-back ()
  (horizon-test--with-state
    (let ((horizon-energy-size '(5 . 30)) (t0 1000000.0))
      (should-not (horizon-energy-on-p))
      (should (= 5 (horizon-energy t0)))
      (should-not (horizon-energy-wait t0))
      (should (= 4 (horizon-energy-add -1 t0)))
      (should (= 3 (horizon-energy-add -1 (+ t0 60))))
      ;; One comes back every half hour, counted from when it stopped being full.
      (should (= 3 (horizon-energy (+ t0 (* 29 60)))))
      (should (= 1 (horizon-energy-wait (+ t0 (* 29 60)))))
      (should (= 4 (horizon-energy (+ t0 (* 31 60)))))
      (should (= 5 (horizon-energy (+ t0 (* 3 3600)))))
      ;; Never below none, never above full.
      (dotimes (_ 9) (horizon-energy-add -1 (+ t0 120)))
      (should (= 0 (horizon-energy (+ t0 120))))
      (should (= 5 (horizon-energy-add 9 (+ t0 180))))
      ;; At none a new lesson waits, when energy is counted at all.
      (let* ((course (horizon-test--course)))
        (horizon-course-write course)
        (dotimes (_ 5) (horizon-energy-add -1))
        (horizon-set-pref :energy t)
        (should-error (horizon-open-lesson (horizon-course "garden") "light") :type 'user-error)
        (horizon-set-pref :energy nil)
        (horizon-open-lesson (horizon-course "garden") "light")
        (should (get-buffer "*horizon*"))))))

(ert-deftest horizon/badges-count-what-was-reached ()
  (horizon-test--with-state
    (should (= 3 (horizon--longest-streak '("2026-01-30" "2026-01-31" "2026-02-01" "2026-02-05"))))
    (should (= 0 (horizon--longest-streak nil)))
    (let ((course (horizon-test--course)))
      (horizon-course-write course)
      (should-not (cl-some (lambda (badge) (plist-get badge :earned)) (horizon-badges)))
      (puthash (horizon-lesson-key course (car (horizon-course-lessons course))) (float-time)
               (plist-get (horizon-state) :lessons))
      (let ((badges (horizon-badges)))
        (should (plist-get (cl-find 'first-lesson badges :key (lambda (b) (plist-get b :id))) :earned))
        (should (equal '(1 . 10) (let ((ten (cl-find 'ten-lessons badges :key (lambda (b) (plist-get b :id)))))
                                   (cons (plist-get ten :have) (plist-get ten :need)))))))))

(ert-deftest horizon/lesson-problems-and-shape ()
  (let* ((course (horizon-test--course))
         (good (horizon-course-lesson course "light"))
         (reading (list :steps '((:type text :props (:text "a")) (:type text :props (:text "b")))))
         (broken (list :steps '((:type pick :props (:prompt "?" :options ((:text "a") (:text "b"))))
                                (:type hologram)))))
    (should-not (horizon-lesson-problems good))
    (should (cl-some (lambda (p) (string-match-p "only reads" p)) (horizon-lesson-problems reading)))
    (should (cl-some (lambda (p) (string-match-p "no right option" p)) (horizon-lesson-problems broken)))
    (should (cl-some (lambda (p) (string-match-p "no part" p)) (horizon-lesson-problems broken)))
    (should (equal '((text) (pick) (number)) (horizon-lesson-shape good)))
    (should (= 0 (horizon-shape-distance '((pick) (plot slider)) '((pick) (plot slider)))))
    (should (= 1 (horizon-shape-distance '((pick) (pick)) '((gaps) (order)))))
    (should (= 0.5 (horizon-shape-distance '((pick) (pick)) '((pick) (order)))))))

(ert-deftest horizon/session-through-a-lesson ()
  (horizon-test--with-state
    (let* ((course (horizon-test--course)) (lesson (horizon-course-lesson course "light")))
      (horizon-course-write course)
      (horizon-session-start course lesson)
      (with-current-buffer "*horizon*"
        (should (string-match-p "1 of 3" (buffer-string)))
        (should (string-match-p "light into sugar" (buffer-string)))
        (horizon-session-continue)
        ;; A wrong answer: the step comes back later.
        (should (string-match-p "Which bed" (buffer-string)))
        (should-not (string-match-p "Continue" (buffer-string)))
        (horizon-ui-run '(answer "q1" 1))
        (horizon-session-continue)
        (should (string-match-p "Too dark" (buffer-string)))
        (should (string-match-p "Continue" (buffer-string)))
        (should (equal '("horizon-continue") horizon-ui--focus))
        (horizon-session-continue)
        (should (string-match-p "Hours of sun" (buffer-string)))
        (should (string-match-p "3 of 4" (buffer-string)))
        (horizon-ui-hold "q2" 7)
        (horizon-session-continue)
        (horizon-session-continue)
        (should (string-match-p "once more" (buffer-string)))
        (horizon-ui-run '(answer "q1" 0))
        (horizon-session-continue)
        (horizon-session-continue)
        (should (string-match-p "Done: Light" (buffer-string)))
        (should (string-match-p "1 of 2" (buffer-string)))
        ;; The concept by the name the course gives it, not by its short name.
        (let ((case-fold-search nil))
          (should (string-match-p "^ *Sun  " (buffer-string))))
        (should (equal "Root depth" (horizon-session--concept-name "root-depth" "garden"))))
      ;; Only the first try counts: q1 was missed, q2 was right.
      (should (horizon-lesson-done-p course lesson))
      (let ((missed (horizon-memory "garden/light/2/q1")) (known (horizon-memory "garden/light/3/q2")))
        (should (equal "sun" (plist-get missed :concept)))
        (should (< (plist-get missed :due) (plist-get known :due))))
      (should (equal '(1 . 2) (horizon-course-progress course)))
      (should (= 3 (cl-count 'answer (horizon-log-events) :key (lambda (e) (plist-get e :what)))))
      ;; What was missed is due again soon, and the review brings it.
      (let* ((later (+ (float-time) 900))
             (entries (cl-letf (((symbol-function 'float-time) (lambda (&rest _) later)))
                        (horizon-session-review-entries))))
        (should (= 1 (length entries)))
        (should (equal '(pick) (mapcar #'horizon-ui-type
                                       (horizon-ui-exercises (plist-get (car entries) :tree)))))))))

(ert-deftest horizon/review-keeps-what-the-exercise-refers-to ()
  (let* ((step (car (horizon-ui-check
                     (copy-tree
                      '(:type stack :children
                        ((:type code :props (:text "lo = 5"))
                         (:type card :props (:title "Two questions")
                          :children
                          ((:type number :id "first" :props (:prompt "What is lo here?" :answer 5))
                           (:type number :id "second" :props (:prompt "And twice that?" :answer 10))))))))))
         (alone (horizon-session--alone step (horizon-ui-find step "second"))))
    ;; The code the question points at stays, the other question goes.
    (should (equal '("second") (mapcar #'horizon-ui-id (horizon-ui-exercises alone))))
    (should (horizon-ui-find alone (horizon-ui-id (car (horizon-ui-children step)))))
    ;; The step itself is as it was.
    (should (= 2 (length (horizon-ui-exercises step))))))

(ert-deftest horizon/session-hint-comes-by-itself ()
  (horizon-test--with-state
    (let* ((course (horizon-test--course)) (lesson (horizon-course-lesson course "light"))
           (horizon-hint-delays '(0.05)))
      (horizon-session-start course lesson)
      (with-current-buffer "*horizon*"
        (horizon-session-continue)
        (should-not (string-match-p "Think of noon" (buffer-string)))
        (should (timerp (horizon-session--get :timer)))
        ;; The timer shows the hint when the view is on screen.  It is run
        ;; by hand: waiting for it failed once on a busy machine (CI).
        (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) (selected-window))))
          (let ((timer (horizon-session--get :timer)))
            (apply (timer--function timer) (timer--args timer))))
        (should (string-match-p "Think of noon" (buffer-string)))))))

(ert-deftest horizon/session-leave-and-come-back ()
  (horizon-test--with-state
    (let* ((course (horizon-test--course)) (lesson (horizon-course-lesson course "light")))
      (horizon-session-start course lesson)
      (with-current-buffer "*horizon*"
        (horizon-session-continue)
        (horizon-session-leave))
      (horizon-session-start course lesson)
      (with-current-buffer "*horizon*"
        (should (string-match-p "2 of 3" (buffer-string)))
        (should (string-match-p "Which bed" (buffer-string)))))))

(ert-deftest horizon/session-back-and-the-theory-again ()
  "A step gone through can be shown again as it was left, and what was
explained before can be looked at below an exercise."
  (horizon-test--with-state
    (let* ((course (horizon-test--course)) (lesson (horizon-course-lesson course "light")))
      (horizon-course-write course)
      (horizon-session-start course lesson)
      (with-current-buffer "*horizon*"
        ;; The first step: no way back, nothing explained before.
        (should-not (string-match-p "Back" (buffer-string)))
        (should-not (assoc "b" (horizon-session--bar)))
        (horizon-session-back)
        (should (string-match-p "1 of 3" (buffer-string)))
        (horizon-session-continue)
        ;; The exercise: the way back, and the theory to look at.
        (should (string-match-p "Back" (buffer-string)))
        (should (string-match-p "Look at the theory" (buffer-string)))
        (should (assoc "b" (horizon-session--bar)))
        (should (assoc "t" (horizon-session--bar)))
        ;; The keyboard is on the exercise, not on the way back.
        (should (equal "q1" (car horizon-ui--focus)))
        (horizon-ui-run '(answer "q1" 0))
        (horizon-session-continue)
        (should (string-match-p "Yes\\." (buffer-string)))
        ;; Answered, there is nothing to look up any more.
        (should-not (string-match-p "Look at the theory" (buffer-string)))
        (horizon-session-continue)
        (should (string-match-p "3 of 3" (buffer-string)))
        (horizon-ui-hold "q2" 7)
        ;; Back: the step before as it was left, answered, and not counted again.
        (let ((answers (lambda () (cl-count 'answer (horizon-log-events)
                                            :key (lambda (event) (plist-get event :what))))))
          (should (= 1 (funcall answers)))
          (horizon-session-back)
          (should (string-match-p "2 of 3" (buffer-string)))
          (should (string-match-p "Yes\\." (buffer-string)))
          (should (horizon-session-step-done-p))
          (horizon-session-back)
          (should (string-match-p "light into sugar" (buffer-string)))
          (horizon-session-continue)
          (horizon-session-continue)
          ;; Forward again: what was typed and not yet checked is still there.
          (should (string-match-p "3 of 3" (buffer-string)))
          (should (= 7 (horizon-ui-held "q2")))
          (should (= 1 (funcall answers))))
        ;; The theory, below: the step before without its exercise is the first one.
        (horizon-session-theory))
      (with-current-buffer "*horizon-theory*"
        (should (string-match-p "light into sugar" (buffer-string)))
        (should-not (string-match-p "Which bed" (buffer-string)))
        (should (string-match-p "Close" (buffer-string)))
        (should-not (string-match-p "Earlier" (buffer-string)))
        (horizon-session-theory-close))
      (should-not (get-buffer "*horizon-theory*"))
      (should (cl-find 'peek (horizon-log-events) :key (lambda (event) (plist-get event :what))))
      (with-current-buffer "*horizon*"
        ;; Left in the middle and taken up again, the way back is still open.
        (horizon-session-leave))
      (horizon-session-start course lesson)
      (with-current-buffer "*horizon*"
        (should (string-match-p "3 of 3" (buffer-string)))
        (horizon-session-back)
        (should (string-match-p "2 of 3" (buffer-string)))
        (should (string-match-p "Which bed" (buffer-string)))))))

(ert-deftest horizon/courses-keep-the-order-one-gives-them ()
  (horizon-test--with-state
    (dolist (name '("alpha" "beta" "gamma"))
      (let ((course (copy-sequence (horizon-test--course))))
        (horizon-course-write (plist-put (plist-put course :id name) :title (capitalize name)))))
    (let ((ids (lambda () (mapcar (lambda (course) (plist-get course :id)) (horizon-courses)))))
      (should (= 3 (length (funcall ids))))
      ;; To the top, to the bottom, one place, and next to another one.
      ;; (Which is the newest of three written in one moment is not said.)
      (horizon-course-move "gamma" 'top)
      (horizon-course-move "alpha" 'bottom)
      (should (equal '("gamma" "beta" "alpha") (funcall ids)))      (should-not (horizon-course-move "gamma" 'up))
      (should-not (horizon-course-move "alpha" 'down))
      (should (horizon-course-move "alpha" 'up))
      (should (equal '("gamma" "alpha" "beta") (funcall ids)))
      (should (horizon-course-move "gamma" '(after . "beta")))
      (should (equal '("alpha" "beta" "gamma") (funcall ids)))
      (should (horizon-course-move "gamma" '(before . "alpha")))
      (should (equal '("gamma" "alpha" "beta") (funcall ids)))
      (should-not (horizon-course-move "nothing" 'up))
      ;; The order is in the state file, and a new course comes first.
      (setq horizon--state nil)
      (should (equal '("gamma" "alpha" "beta") (funcall ids)))
      (horizon-course-write (plist-put (plist-put (copy-sequence (horizon-test--course)) :id "delta")
                                       :title "Delta"))
      (should (equal '("delta" "gamma" "alpha" "beta") (funcall ids)))
      ;; At home: lines to put in order, and the keys on a course.
      (let ((horizon--sorting nil) (horizon-home-function #'horizon))
        (save-window-excursion
          (horizon)
          (with-current-buffer horizon-home-buffer
            (should (string-search "Put in order" (buffer-string)))
            (horizon--home-emit 'sort)
            (should horizon--sorting)
            (should (string-search "Newest first again" (buffer-string)))
            (should (string-search "Drag" (horizon-ui-describe
                                           (cddr (horizon-ui--place '("sort-name-beta"))))))
            (setq horizon-ui--focus '("sort-down-gamma"))
            (should (eq 'horizon-course-down (key-binding (kbd "M-<down>"))))
            (horizon-course-down)
            (should (equal '("delta" "alpha" "gamma" "beta") (funcall ids)))
            ;; The keyboard went with the course.
            (should (equal '("sort-down-gamma") horizon-ui--focus))
            (horizon--home-emit 'move "beta" 'top)
            (should (equal '("beta" "delta" "alpha" "gamma") (funcall ids)))
            (horizon--home-emit 'sort-forget)
            (should-not (horizon-pref :course-order))
            (horizon--home-emit 'sort)
            (should-not horizon--sorting)))))))

(provide 'horizon-session-test)
;;; horizon-session-test.el ends here
